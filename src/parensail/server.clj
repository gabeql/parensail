(ns parensail.server
  "The interactive core. It owns the session, the terminal and every decision,
  and offers the live interface a fixed set of operations. While live code is
  as released, a command from it counts as the person's own. After a change, an
  operation that widens access or shows other data needs the person's key."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.protocol.a2a :as a2a]
            [parensail.session.activity :as activity]
            [parensail.session.attachment :as attachment]
            [parensail.workspace.code :as code]
            [parensail.config :as config]
            [parensail.agent.controls :as controls]
            [parensail.ui.approval :as approval]
            [parensail.ui.glass :as glass]
            [parensail.hooks :as hooks]
            [parensail.session.history :as history]
            [parensail.image :as image]
            [parensail.agent.goal :as goal]
            [parensail.agent.jobs :as jobs]
            [parensail.protocol.link :as link]
            [parensail.ui.links :as links]
            [parensail.session.ledger :as ledger]
            [parensail.session.memory :as memory]
            [parensail.protocol.mcp :as mcp]
            [parensail.session.media :as media]
            [parensail.security.permissions :as permissions]
            [parensail.workspace.project :as project]
            [parensail.platform :as platform]
            [parensail.provider :as provider]
            [parensail.provider.access :as access]
            [parensail.release :as release]
            [parensail.runtime :as runtime]
            [parensail.security.sandbox :as sandbox]
            [parensail.session.core :as session]
            [parensail.setup :as setup]
            [parensail.setup.search :as search]
            [parensail.session.sessions :as sessions]
            [parensail.session.transcript :as transcript]
            [parensail.workspace.directory :as workspace])
  (:import [java.time Duration]
           [java.util.concurrent ExecutorService Executors]))

(def ^:private operator-operations
  "REPL functions that a command may call for the person. All of them only read."
  #{"skill/load" "rule/load"})

;; State that the interface mirrors

(defn- view [{:keys [image windows]} {:keys [settings state policy paths] :as session}]
  {:id (:id session) :saved? (boolean (:store session))
   :state (-> @state (dissoc :messages) (update :context select-keys [:through :summary])
              (update-in [:context :summary] some?))
   :policy @policy :paths @paths
   :settings (assoc (select-keys settings [:workspace :scratch-origin :save? :switched? :read-only? :context-windows
                                           :executables])
                    :init? (boolean (:init settings))
                    :profile (select-keys (:profile settings) [:context-windows]))
   :meter (activity/snapshot (:meter session))
   :skills (:skills session) :rules (:rules session) :sources (:sources session) :web-results @(:web-results session)
   :functions (update-vals (session/functions session) :usage)
   :jobs (update-vals @(:jobs session) #(select-keys % [:model :task :write? :requests :doing :state :question]))
   :running (jobs/running (:background session)) :goal (goal/label (:goals session))
   :hooks (:hooks session)
   :worker? (some? @(:worker session))
   :open-page? (some? (:open-page! session))
   :windows @windows :build (runtime/info) :live (image/status image)})

(defn- status
  "What the terminal shows of the chat outside its screen."
  [{:keys [glass]} {:keys [state settings] :as session}]
  (assoc (if-let [{:keys [action]} (glass/asked glass)]
           {:state "blocked" :kind (if (:login action) "auth" "permission") :text (approval/question action)}
           (session/standing session))
         :title (or (history/title @state) (.getName (io/file (:workspace settings))))))

(defn- push!
  "Sends what changed since the last push to the current image."
  [{:keys [current peer] :as server}]
  (locking peer
    (when-let [{:keys [link] :as sent} @peer]
      (when-let [session @current]
        (let [now (view server session)
              changed? (image/send-messages! link (:messages @(:state session)))]
          (glass/status! (:glass server) (status server session))
          (when-not (= now (:view sent)) (link/tell! link :session now))
          (when (or changed? (not= now (:view sent))) (link/tell! link :changed))
          (swap! peer #(when % (assoc % :view now))))))))

(defn- watch! [server {:keys [state policy paths web-results jobs background goals]}]
  (doseq [source [state policy paths web-results jobs background (:state goals)]]
    (add-watch source ::push (fn [_ _ before after] (when-not (identical? before after) (push! server))))))

(defn- event!
  "Shows an event. A notice from before the interface starts waits for it, and one
  from after its end is printed when the terminal is free."
  [{:keys [peer unsent said current]} event]
  (when current (a2a/changed! (:post (:settings @current)) event))
  (let [notice? (= :notice (:type event))]
    (if-let [{:keys [link]} @peer]
      (do (when notice? (swap! said #(vec (take-last 20 (conj % (:text event))))))
          (link/tell! link :event event))
      (when notice? (swap! unsent conj event)))))

;; Turns that outlive their interface

(def ^:private continue-limit
  "How often work goes on by itself without a complete turn. What brings the
  interface down can be the work itself."
  3)

(defn- continue-lost!
  "Goes on with a turn that ended because its interface crashed. Both the end of
  the turn and the start of the next interface call this, in either order."
  [{:keys [current peer lost] :as server}]
  (locking peer
    (let [{:keys [link ready?]} @peer]
      (when (and ready? (not (link/closed? link)))
        (when-let [{:keys [end tries]} (first (reset-vals! lost nil))]
          (let [seconds (when end (quot (- end (System/nanoTime)) 1000000000))]
            (cond
              (> tries continue-limit) (do (goal/pause! (:goals @current) "")
                                           (event! server {:type :notice :text "This task was cut off several times. Use (continue) to go on."}))
              ;; The next turn for the goal looks at what this one has done.
              (goal/active? (:goals @current)) (goal/announce-again! (:goals @current))
              (or (nil? seconds) (pos? seconds)) (link/tell! link :event (cond-> {:type :continue} seconds (assoc :seconds seconds))))))))))

(defn- name-chat!
  "Tells the launcher which chat to open again. It starts the app after a reload,
  and after a crash."
  [{:keys [id settings]}]
  (spit (System/getProperty "parensail.restart")
        (pr-str (cond-> {:resume id}
                  ;; The model of this chat belongs to the service that the person chose here.
                  (:provider-changed? settings) (assoc :provider (name (:provider settings)) :provider-changed? true)
                  (:switched? settings) (assoc :directory (:workspace settings) :switched? true)))))

(defn- begin-turn!
  "Notes on disk that a turn runs, for the next process if this one dies."
  [{:keys [current tries]} seconds]
  (let [{:keys [ledger] :as session} @current]
    (when ledger
      (ledger/put! ledger :turn "now" (cond-> {:tries @tries} seconds (assoc :end (+ (System/currentTimeMillis) (* 1000 (long seconds))))))
      (when (System/getProperty "parensail.restart") (name-chat! session)))
    #(ledger/remove! ledger :turn "now")))

(defn- cut-off!
  "Takes up a turn that ran when an earlier process of this chat died."
  [{:keys [current lost tries]}]
  (let [{:keys [ledger state]} @current
        {:keys [end] n :tries} (get (ledger/entries ledger :turn) "now")]
    (when (and n (:interrupted? @state))
      (reset! tries (inc n))
      (reset! lost {:tries (inc n) :end (when end (+ (System/nanoTime) (* 1000000 (- end (System/currentTimeMillis)))))}))))

(defn- lasting!
  "Runs a turn for the interface. If that crashes meanwhile, the next one goes on,
  and so does the next process if this one dies."
  [{:keys [current peer lost tries touched said] :as server} seconds run!]
  (reset! touched true)
  (reset! said [])
  (let [link (:link @peer)
        fallen? #(boolean (and link (link/closed? link)))
        end (when seconds (+ (System/nanoTime) (* 1000000000 (long seconds))))
        end-turn! (begin-turn! server seconds)]
    (try
      (let [ran? (run!)]
        (reset! tries 0)
        ;; Only a turn makes the next one due.
        (when-not (false? ran?) (goal/turn-ended! (:goals @current) nil)))
      nil
      (catch Throwable e
        (if (fallen?)
          (do (reset! lost {:end end :tries (swap! tries inc)})
              (continue-lost! server))
          (goal/turn-ended! (:goals @current) e))
        (throw e))
      (finally (end-turn!)))))

;; Consent

(defn- full-access? [{:keys [current]}] (= :full (:mode @(:policy @current))))

(defn- confirm!
  "Released code relays what the person typed. Changed code might not, so ask. With full
  access there is nothing left that it could gain."
  ([server text] (confirm! server text nil))
  ([{:keys [image glass confirmed] :as server} text once]
   (when (and (image/modified? image) (not (contains? @confirmed once)) (not (full-access? server)))
     (when-not (true? (glass/ask! glass {:widen text}))
       (throw (ex-info "Declined." {})))
     (when once (swap! confirmed conj once)))))

(defn- controls
  "The functions that the interface offers to the REPL. A new image, or a change to
  the running one, can have others."
  [{:keys [peer glass current offered again] :as server}]
  (or @offered
      (when-let [{:keys [link]} @peer]
        (reset! offered
                (controls/functions
                 (link/call! link :controls)
                 {:run! (fn [name args]
                          ;; The agent goes on after an update that it asked for.
                          (when (and (= "reload" name) (= "agent" session/*lane*)) (reset! again true))
                          (link/call! (or (:link @peer) (throw (ex-info "The interface is restarting. Try again." {})))
                                      :control name args))
                  :ask! (fn [request]
                          (or (full-access? server)
                              (if (and (= "agent" session/*lane*) (permissions/unattended? (:policy @current)))
                                (throw (ex-info "Not run: this needs the user, who is away. Continue other work and report it." {}))
                                (glass/ask! glass request))))})))))

(defn- model-window [{:keys [windows]} settings]
  #(or (config/context-window settings %) (get @windows %)))

(defn- publish! [{:keys [peer settings current]} {:keys [id] :as session}]
  (when-let [post (:post settings)]
    (a2a/serve! post (assoc session :desktop!
                            (fn [op {:keys [text]}]
                              (let [{:keys [link ready?]} @peer]
                                (when (and ready? link (identical? session @current))
                                  (true? (link/call! link :desktop id op text)))))))))

(defn- open! [{:keys [settings] :as server} options]
  (let [opened (session/open-session (merge settings options))]
    (watch! server opened)
    (session/warm! opened)
    opened))

(def ^:private early-limit "The characters that can wait for the interface." 100000)

(defn- type!
  "Gives typed text to the interface. What comes while none is open, or while another
  one is to take over, waits for the next one. Before the first one there is no draft and no work, so there Ctrl+C leaves."
  [{:keys [peer early finished]} text]
  (locking early
    (let [{:keys [link ready?]} @peer
          {:keys [opened? held?] :as before} @early
          waiting (str (:text before) text)]
      (cond
        (and ready? (not held?) (or (= "" waiting) (link/tell! link :input waiting))) (reset! early {:text "" :opened? true})
        (and (not opened?) (str/includes? text "\u0003")) (deliver finished :exit)
        :else (swap! early assoc :text (subs waiting 0 (min early-limit (count waiting))))))
    nil))

(defn- hold!
  "Keeps typed text back, or gives it to the interface again."
  [{:keys [early] :as server} on?]
  (locking early (swap! early assoc :held? on?))
  (when-not on? (type! server "")))

(defn- pasted-images [readings]
  (some (fn [paths] (when (every? media/image-file? paths) (mapv media/read-file paths))) readings))

(defn- attach!
  "Puts the images of a paste or of the clipboard in the draft. The request comes
  from the terminal's keys, never from the live image, which learns only the
  references. A paste that names no images stays text."
  [{:keys [peer staged labels current] :as server} {:keys [clipboard? paths text]}]
  (let [tell! (fn [& message] (when-let [{:keys [link]} @peer] (apply link/tell! link message)))
        paste! (fn [text] (type! server (str "\u001b[200~" text "\u001b[201~")))]
    (try
      (if-let [images (if clipboard? [(media/clipboard!)] (pasted-images paths))]
        (let [used (concat (keys @labels) (keys (attachment/labelled (:messages @(:state @current)))))
              added (map attachment/label (iterate inc (attachment/next-number used)))
              added (zipmap added (mapv #(media/add! staged %) images))]
          (swap! labels merge added)
          (tell! :attach added)
          ;; As typed text: JLine repeats a paste that it reads together with an earlier one.
          (type! server (str (str/join " " (attachment/labels (str/join (keys added)))) " ")))
        (paste! text))
      (catch clojure.lang.ExceptionInfo e
        (when text (paste! text))
        (event! server {:type :notice :text (ex-message e)})))))

(defn- check-background!
  "Work in the background belongs to an open chat in one directory. What replaces
  that must not end it without a word."
  [{:keys [current]} what & [reason]]
  (let [n (jobs/running (:background @current))]
    (when (pos? n)
      (throw (ex-info (str (when reason (str reason " ")) n (if (= 1 n) " job still runs" " jobs still run") " in the background, and " what " ends "
                           (if (= 1 n) "it" "them") ". Wait, or use (stop) first. (jobs) shows what runs.") {})))))

(defn- switch! [{:keys [current settings labels] :as server} selector]
  (let [old @current
        fork? (= :fork selector)
        id (when (string? selector) selector)]
    (check-background! server "another chat")
    ;; A new session starts with the permissions of the launch.
    (confirm! server (cond id (str "Open saved conversation " id "?")
                           fork? "Fork this conversation, with the permissions that Parensail was started with?"
                           :else "Start a new conversation, with the permissions that Parensail was started with?"))
    (when (and selector (not (:save? settings))) (throw (ex-info "Session history is disabled." {})))
    ;; Validate and open the replacement before releasing the active session.
    (let [opened (open! server (cond-> (assoc (dissoc (:settings old) :fork :source) :resume id)
                                 fork? (assoc :fork (:id old) :source ((:fork-snapshot old)))))]
      (reset! current opened)
      (publish! server opened)
      (reset! labels {})
      ((:close! old))
      {:from (:id old) :id (:id opened)})))

(defn- find-chat [{:keys [settings current]} selector]
  (let [settings (merge settings (select-keys (:settings @current) [:workspace]))]
    (if (re-matches #"(?i)[0-9a-f]{8}[0-9a-f-]*" selector)
      [(history/locate settings selector)]
      (vec (take 21 (sessions/matching (history/all-recent settings) selector))))))

(defn- move! [{:keys [current] :as server} path]
  (when-let [options (workspace/change (:settings @current) path)]
    (check-background! server "another directory")
    (confirm! server (str "Change the working directory to " (pr-str (:workspace options)) "?"))
    (let [moved (session/move! @current (assoc options :shown-workspace (:workspace options)))]
      (watch! server moved)
      (session/warm! moved)
      (reset! current moved)
      (publish! server moved)
      (:workspace options))))

(defn- resume-line [{:keys [id state store settings]}]
  (when (and store (or (:pending @state) (seq (:messages @state))))
    (let [dir (:workspace settings)]
      (str "parensail "
           (when (and (or (:switched? settings) (:directory settings)) (not (re-find #"[\p{C}]" dir)))
             (str "-C '" (str/replace dir "'" "'\\''") "' "))
           "resume " (subs id 0 8)))))

(defn- reload! [session]
  (when-not (session/reloadable? session)
    (throw (ex-info "Reload requires a saved conversation and the parensail launcher." {})))
  (name-chat! session))

(defn- live! [{:keys [image glass confirmed] :as server} action]
  (let [result (case action
                 nil (image/status image)
                 :save (image/save! image (fn [request]
                                            (when-not (true? (glass/ask! glass request))
                                              (throw (ex-info "Not saved." {})))))
                 :undo (image/rollback! image)
                 :reset (image/reset! image))]
    (when action (reset! confirmed #{}))
    (push! server)
    result))

;; Model services

(defn- service
  "The settings of a chat with a service of the settings file, and its connection."
  [{:keys [current]} {:keys [provider model]}]
  (let [{:keys [settings state]} @current
        env #(System/getenv %)
        fresh (config/settings (config/read-config (:config settings))
                               {:provider (name provider) :model (or model (:model @state))} env)
        fresh (merge settings {:model-override nil}
                     (select-keys fresh [:provider :profile :providers :model :private-files])
                     (when-not (= (keyword (:provider settings)) (keyword provider)) (select-keys fresh [:effort])))]
    (assoc fresh :connection (access/connect fresh env) :provider-changed? true)))

(defn- setup!
  "The person's own act: the core shows the questions and takes the keys."
  [{:keys [current glass settings chosen] :as server}]
  (when (:read-only? settings) (throw (ex-info "This is a read-only session." {})))
  (confirm! server "Open the settings of your model services?")
  (let [{:keys [settings]} @current
        {:keys [text use]} (try (glass/converse! glass #(setup/converse! {:env (fn [name] (System/getenv name)) :file (config/settings-file (:config settings))
                                                                          :settings settings :running (some-> (:provider settings) keyword)} %))
                                (catch clojure.lang.ExceptionInfo e (if (setup/quit? e) {:text (ex-message e)} (throw e))))]
    (when use (reset! chosen (service server use)))
    {:text text :change? (some? use)}))

(defn- use-service!
  "Goes on with the service that the person chose. For the idle lane."
  [{:keys [current chosen offered windows] :as server}]
  (when-let [{:keys [model effort] :as settings} (first (reset-vals! chosen nil))]
    (reset! windows {})
    (let [session (session/renew! @current (assoc settings :model-window (model-window server settings)))]
      (watch! server session)
      (reset! current session)
      (publish! server session)
      (reset! offered nil)
      (session/set-model! session model)
      (session/set-effort! session effort)))
  nil)

(defn- account
  "The service with this name that signs the person in, or nil if an MCP server has it."
  [{:keys [current]} name]
  (let [{:keys [settings]} @current
        profile (get-in settings [:providers (keyword name)])]
    (when (and (:sign-in profile) (not (contains? (:mcp settings) (keyword name))))
      profile)))

(defn- accounts [{:keys [current] :as server}]
  (for [id (sort (keys (get-in @current [:settings :providers]))) :let [profile (account server (name id))] :when profile]
    {:server (name id) :state (if (access/signed-in? (access/lasting @current) id profile) :signed-in :needed)}))

(declare take-over!)

(defn- updated-note []
  (str "Background notification, not a new instruction: Parensail now runs revision " (:revision (runtime/info))
       ". This chat and its REPL went on. Continue only the requested work."))

(defn- restart!
  "Ends this process. The launcher starts the installed release and resumes the chat."
  [{:keys [current finished] :as server} reason]
  (check-background! server "a restart" reason)
  (reload! @current)
  (deliver finished :reload))

(defn- read-hooks
  "The hooks as their file has them now."
  [file]
  (try (hooks/read-hooks file)
       (catch clojure.lang.ExceptionInfo e
         (throw (ex-info (str "Nothing was reloaded, and your earlier hooks stay active. " (ex-message e)) {} e)))))

(defn- replace-hooks! [{:keys [current offered] :as server} hooks]
  (let [session (session/renew! @current {:hooks hooks})]
    (watch! server session)
    (reset! current session)
    (publish! server session)
    (reset! offered nil)
    (event! server {:type :notice :text (str "Loaded your hooks again: " (str/join ", " (:hooks session)) ".")})))

(defn- update!
  "Loads the installed release and the person's hooks into this process."
  [{:keys [settings] :as server}]
  (confirm! server "Update Parensail to the release that is installed now?")
  (let [running (release/running)
        installed (release/installed)
        {:keys [text restart? current?]} (release/problem running installed)
        file (:hooks-file settings)
        ;; First, because a new process does not start with a wrong file.
        hooks (when file (read-hooks file))
        server (cond-> server file (assoc-in [:settings :hooks] hooks))]
    (cond
      restart? (restart! server text)
      (and current? file) (replace-hooks! server hooks)
      text (throw (ex-info text {}))
      :else (let [revision (str (:revision (:build installed)))
                  note (str "Updated Parensail to " (subs revision 0 (min 7 (count revision))) ".")]
              (release/replace! running installed
                                ;; The var has the new code by then.
                                #(#'take-over! server note))))))

(defn- operations [{:keys [current peer glass settings windows finished] :as server}]
  (let [session #(deref current)
        workspace #(get-in @current [:settings :workspace])
        op (fn [f] (fn [& args] (let [value (apply f args)] (push! server) value)))]
    (update-vals
     {:prompt (fn [text seconds]
                (some-> (:post settings) a2a/person!)
                (lasting! server seconds
                          #(if seconds
                             (session/prompt! (session) text (Duration/ofSeconds seconds))
                             ((:prompt! (session)) text))))
      :attach-files (fn [prompt] (session/attach-files (session) prompt))
      :evaluate (fn [code]
                  (when (= :ask (:mode @(:policy (session)))) (confirm! server (str "Evaluate in workspace:\n" code)))
                  (binding [session/*lane* "person"] (session/evaluate! (session) code)))
      ;; Only the console offers this. The agent has host/run, which asks.
      :shell (fn [line]
               (confirm! server (str "Run outside the sandbox, with the rights of your account?\n" line))
               (session/shell! (session) line))
      :helpers (fn [] (session/helpers! (session)))
      :invoke (fn [name & args]
                (when-not (operator-operations name) (throw (ex-info "Unavailable operation." {})))
                (binding [session/*lane* "person"] (apply (get-in (session) [:operations name :invoke]) args)))
      :set-model (fn [model] (session/set-model! (session) model) nil)
      :set-effort (fn [effort] (session/set-effort! (session) effort) nil)
      :permit (fn [mode]
                (when (#{:workspace :auto :full} mode) (confirm! server (str "Change the permission mode to " (name mode) "?")))
                (permissions/change! (:policy (session)) mode)
                (when (not= mode :full)
                  (when-let [service (:navigation (session))] (code/revoke! service)))
                nil)
      :change-rule (fn [kind rule]
                     (when-not (= :deny kind)
                       (confirm! server (if kind (str "Save this permission rule for the project? " (name kind) " " rule) (str "Remove this permission rule? " rule))))
                     (session/change-rule! (session) kind rule))
      :add-read (fn [path]
                  ;; Show and grant the real path. A link can have a harmless name.
                  (let [path (sandbox/read-path (workspace) path)]
                    (confirm! server (str "Let the agent read " (pr-str path) "?"))
                    (session/add-read! (session) path path)))
      :open-page (fn [& args] (apply (:open-page! (session)) args))
      :switch (fn [selector] (switch! server selector))
      :move (fn [path] (move! server path))
      :chats (fn []
               (confirm! server "Let changed live code list your saved conversations?" :chats)
               (if (:save? settings) (vec (take 2000 (history/all-recent (:settings (session))))) []))
      :find-chat (fn [selector]
                   (confirm! server "Let changed live code list your saved conversations?" :chats)
                   (find-chat server selector))
      :read-chat (fn [selector what]
                   (confirm! server (str "Show saved conversation " selector "?"))
                   (let [{:keys [id messages]} (history/read-snapshot (:settings (session)) selector)]
                     {:id id :messages (transcript/select messages what)}))
      ;; The agent has the same facts, and can also remove them.
      :memories (fn [] (if-let [memory (:memory (session))]
                         (memory/all memory)
                         (throw (ex-info "Memory is off in this session." {}))))
      :logins (fn []
                (confirm! server "Let changed live code list your connected services?" :logins)
                (into (mcp/logins (:clients (session))) (accounts server)))
      :mcp-servers (fn []
                     (confirm! server "Let changed live code list your connected services?" :logins)
                     (mcp/listing (:clients (session))))
      :setup (fn [] (setup! server))
      :use-service (fn [] (use-service! server))
      :login (fn [name]
               (when (:read-only? settings) (throw (ex-info "This is a read-only session." {})))
               (confirm! server (str "Sign in to " (pr-str name) " in your browser?"))
               (if-let [profile (account server name)]
                 (access/sign-in! (assoc (access/lasting (session)) :event! #(event! server (dissoc % :address))) (keyword name) profile)
                 (mcp/sign-in! (:clients (session)) (keyword name))))
      :logout (fn [name]
                (when (:read-only? settings) (throw (ex-info "This is a read-only session." {})))
                (confirm! server (str "Remove the stored sign-in for " (pr-str name) "?"))
                (if-let [profile (account server name)]
                  (access/sign-out! (access/lasting (session)) (keyword name) profile)
                  (mcp/sign-out! (:clients (session)) (keyword name))))
      :forget-memory (fn [id]
                       ;; A store of other people. A hook can keep the agent from this.
                       (when (str/includes? (str id) "/") (confirm! server (str "Remove the fact " (pr-str id) " from its store?")))
                       (memory/forget! (:memory (session)) id))
      :diff (fn [path] (project/diff (workspace) path))
      :candidates (fn [] (project/candidates (workspace)))
      :git-status (fn [dir] (when (= dir (workspace)) (project/status dir)))
      :directories (fn [prefix]
                     (confirm! server "Let changed live code list your directories?" :directories)
                     (workspace/directories (or (get-in (session) [:settings :scratch-origin]) (workspace)) prefix))
      :catalog (fn []
                 (let [models (provider/catalog (get-in (session) [:settings :connection]))]
                   (reset! windows (into {} (keep (fn [{:keys [id context-window]}] (when context-window [id context-window]))) models))
                   models))
      :reloadable (fn [] (session/reloadable? (session)))
      :cancel-work (fn []
                     (when-let [post (:post settings)] (a2a/cancel! post "The user stopped the work of this chat."))
                     (goal/pause! (:goals (session)) "You stopped all work.")
                     ((:cancel-work! (session)))
                     nil)
      :jobs (fn [] (jobs/listing (:background (session))))
      :job-result (fn [id offset] (jobs/result (:background (session)) id offset false))
      :stop-job (fn [id] (jobs/stop! (:background (session)) id))
      :wake (fn [_] (lasting! server nil #(session/wake! (session))))
      :pursue (fn [] (lasting! server nil #(boolean (session/pursue! (session)))))
      :goal (fn [action & args]
              (let [goals (:goals (session))
                    said (case action
                           :show (goal/describe goals)
                           :start (apply goal/start! goals args)
                           :pause (do (goal/pause! goals "You asked for it.") (goal/describe goals))
                           :resume (goal/resume! goals)
                           :clear (goal/clear! goals))]
                (goal/announce! goals)
                said))
      :receive (fn []
                 (let [link (:link @peer)]
                   (session/receive! (session) #(boolean (and link (link/closed? link)))))
                 nil)
      :aside (fn [question] (session/aside! (session) question))
      ;; :compact is what a turn asks for.
      :summarize (fn [instructions] (session/compact! (session) instructions))
      :update (fn []
                (try (update! server)
                     ;; Nothing was replaced, so no later interface may go on because of it.
                     (catch Throwable e (reset! (:again server) false) (throw e)))
                nil)
      :updated (fn [] (lasting! server nil #(session/prompt! (session) (updated-note))))
      :live (fn [action] (live! server action))
      :copy (fn [text]
              (when (and (image/modified? (:image server)) (not (glass/recent-key? glass)))
                (throw (ex-info "Changed live code can copy only right after a key." {})))
              (glass/copy! glass text))
      :finish (fn [outcome]
                (deliver finished outcome)
                nil)}
     op)))

(defn- tells [{:keys [glass draft current]}]
  {:waiting (fn [on?] (some-> @current :background (jobs/press! on?)))
   :now (fn [] (some-> @current session/cut-reply!))
   :frame (fn [frame]
            (when-let [text (:draft frame)] (when (and (string? text) (< (count text) 200000)) (reset! draft text)))
            (glass/frame! glass frame))
   :print (fn [text] (glass/print! glass text))
   :repaint (fn [] (glass/repaint! glass))
   :withdraw (fn [answer] (glass/withdraw! glass answer))})

(defn- show-status! [glass {:keys [definitions saved? evaluated?]}]
  (glass/banner! glass (when (or evaluated? (and (seq definitions) (not saved?)))
                         "Live code changed · (live) · Ctrl+\\ to restore")))

(defn- start-interface!
  "Runs for each new image, before anything else uses it."
  [{:keys [peer glass draft labels interface image started offered touched said]} server link]
  (locking peer (reset! peer {:link link}))
  (reset! offered nil)
  (push! server)
  (let [;; The screen of the interface before this one had these notes, which no chat saves.
        told @said
        [again?] (reset-vals! started true)
        colors (glass/colors glass)]
    (link/call! link :start (assoc interface :inline? (:inline? glass) :colors colors :draft @draft :attachments @labels
                                   :note (when (seq told) (str/join "\n" told)) :again? again? :touched? @touched))
    ;; A slow terminal can answer while the interface opens and takes no messages yet.
    (let [now (glass/colors glass)]
      (when-not (= colors now) (link/tell! link :colors now))))
  (link/tell! link :size (glass/region glass))
  (locking peer (swap! peer #(when % (assoc % :ready? true))))
  (hold! server false)
  (when-let [{:keys [goals state]} @(:current server)]
    (when-not (or @(:lost server) (:running-effort @state)) (goal/announce-again! goals)))
  (continue-lost! server)
  (when (first (reset-vals! (:again server) false)) (link/tell! link :event {:type :updated}))
  ;; An image may have stopped between a completion event and its queued turn.
  (when-let [pool (:background @(:current server))]
    (doseq [id (jobs/ready pool)] (link/tell! link :event {:type :job-ready :id id :wake? true})))
  (when-let [post (:post (:settings server))]
    (dotimes [_ (a2a/waiting post)] (link/tell! link :event {:type :peer-message})))
  (run! #(event! server %) (first (reset-vals! (:unsent server) [])))
  (show-status! glass (image/status image)))

(defn- wiring
  "What the live image can call and tell. self is an atom with the server."
  [self {:keys [glass finished] :as base}]
  {:calls (fn [op] (get (:operations @self) op))
   :tells (tells base)
   :start! (fn [link] (start-interface! @self @self link))
   :hold! (fn [on?] (hold! @self on?))
   :on-start (fn [] (glass/starting! (:glass base)))
   :on-stage (fn [text] (glass/stage! (:glass base) text))
   :on-note (fn [note] (event! base {:type :notice :text note}))
   :on-change (fn [status]
                (reset! (:confirmed base) #{})
                (reset! (:offered base) nil)
                (show-status! glass status))
   :on-fatal (fn [message] (deliver finished {:fatal message}))
   :confirm-continue! (fn [n] (or (full-access? base) (true? (glass/ask! glass {:continue n}))))})

(defn- take-over!
  "Gives everything that runs to the code that is loaded now. Changes nothing
  before the new release has passed its test turn."
  [{:keys [self current image settings offered] :as server} note]
  ;; The release that started this process can have kept the terminal.
  (platform/leave-terminal!)
  (let [;; The release before can have had no such entry.
        server (merge {:chosen (atom nil) :early (atom {:text "" :opened? true}) :touched (atom true) :said (atom [])} server)
        image (image/rewire image (wiring self server))
        server (assoc server :image image :settings (assoc settings :image image))
        server (assoc server :operations (operations server))]
    (image/try-release! image)
    (let [session (session/renew! @current {:image image :hooks (:hooks settings)})]
      (watch! server session)
      (reset! current session)
      (publish! server session)
      (reset! self server)
      (reset! offered nil)
      (image/update! image note))))

(defn run
  "Serves one interactive terminal until the person leaves. Returns :reload, or a
  command line that resumes the conversation, or nil."
  [settings]
  (let [server (atom nil)
        peer (atom nil)
        tries (atom 0)
        ;; Reading an image takes a moment. The keys after it must wait, but the
        ;; core's own keys must not.
        ^ExecutorService inputs (Executors/newSingleThreadExecutor (.factory (Thread/ofVirtual)))
        glass (glass/connect
               {:inline? (:inline settings) :mouse? (:mouse settings)
                :on-input (fn [text]
                            (image/person-present! (:image @server))
                            (.execute inputs #(do (some-> (:current @server) deref session/seen!)
                                                  (type! @server text))))
                :on-attach (when-not (:direct? settings)
                             (fn [source]
                               (image/person-present! (:image @server))
                               (.execute inputs #(attach! @server source))))
                :on-size (fn [size] (when-let [{:keys [link]} @peer] (link/tell! link :size size)))
                :on-colors (fn [colors] (when-let [{:keys [link]} @peer] (link/tell! link :colors colors)))
                :on-pause (fn [on?]
                            (a2a/changed! (:post (:settings @server)) {:type :question})
                            (when-let [{:keys [link]} @peer] (link/tell! link :paused on?))
                            (push! @server))
                :find-file (links/finder #(when-let [{:keys [settings dirs]} (some-> (:current @server) deref)]
                                            (cons (:workspace settings) @dirs)))
                :on-reset #(glass/offer-recovery! (:glass @server) (image/modified? (:image @server)))
                :on-recover (fn [choice]
                              ;; The person may want to be rid of the work, too.
                              (reset! tries continue-limit)
                              (image/recover! (:image @server) choice))})
        finished (promise)
        base {:self server :again (atom false) :peer peer :lost (atom nil) :tries tries :unsent (atom []) :glass glass :current (atom nil) :windows (atom {}) :chosen (atom nil) :confirmed (atom #{}) :draft (atom "") :early (atom {:text "" :opened? false}) :touched (atom false) :said (atom [])
              :staged (atom {}) :labels (atom {})
              :finished finished :started (atom false) :offered (atom nil)
              :interface (assoc (select-keys settings [:direct? :verbose :trace :resume :welcome :message]) :mouse? (:mouse settings))}
        live (image/open settings (wiring server base))
        app (assoc base :image live)
        post (when-not (or (:direct? settings) (:read-only? settings) (:budget settings) (false? (:peers settings)))
               (a2a/open settings #(event! base %)))
        settings (assoc settings :post post :image live :interactive? true :background? (not (:budget settings))
                        :model-window (model-window base settings)
                        :staged (:staged base)
                        :controls #(controls @server)
                        :approve #(glass/ask! glass %)
                        :asked #(glass/asked glass) :answer-asked! #(glass/answer! glass %1 %2)
                        :event! #(event! base %))
        app (assoc app :settings settings)
        app (assoc app :operations (operations app))]
    (reset! server app)
    (Thread/startVirtualThread release/remove-unused!)
    (try
      (reset! (:current app) (open! app {}))
      (cut-off! app)
      (when-let [text (search/advise! settings)] (event! app {:type :notice :text text}))
      (doseq [text (:plugin-notes settings)] (event! app {:type :notice :text text}))
      (publish! app @(:current app))
      (glass/type-ahead! glass)
      (glass/start! glass #(deliver finished :exit))
      ;; Beside this, so that the person can leave before the interface opens.
      (Thread/startVirtualThread
       #(try (image/start! live)
             (catch Throwable e (deliver finished {:fatal (or (ex-message e) (str e))}))))
      (let [outcome @finished
            active @(:current app)]
        ;; After a crash or a restart, the work on messages goes on.
        (when (and post (= :exit outcome)) (a2a/cancel! post "The chat was closed."))
        (cond
          (:fatal outcome) (throw (ex-info (str (:fatal outcome) (when-let [line (some-> active resume-line)] (str "\n" line))) {}))
          (= :reload outcome) :reload
          :else (resume-line active)))
      (finally
        (reset! peer nil)
        (when post ((:close! post)))
        (.shutdownNow inputs)
        ((:close! glass))
        (image/close! live)
        (try (when-let [{:keys [ledger] :as active} @(:current app)]
               ;; The person left, so the next start does not go on by itself.
               (ledger/remove! ledger :turn "now")
               ((:close! active)))
             (finally (run! #(println (:text %)) @(:unsent app))))))))
