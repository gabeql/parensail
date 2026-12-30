(ns parensail.ui.console
  "The interactive client. It runs in the live image: commands, completion and
  the conversation on screen. The core holds the session itself."
  (:require [clojure.string :as str]
            [parensail.session.attachment :as attachment]
            [parensail.builtins :as builtins]
            [parensail.ui.client :as client]
            [parensail.commands :as commands]
            [parensail.agent.controls :as controls]
            [parensail.ui.editor :as editor]
            [parensail.image.pulse :as pulse]
            [parensail.session.history :as history]
            [parensail.ui.interaction :as interaction]
            [parensail.ui.markdown :as markdown]
            [parensail.ui.ribbon :as ribbon]
            [parensail.ui.screen :as screen]
            [parensail.session.sessions :as sessions]
            [parensail.ui.terminal :as term]
            [parensail.ui.views :as views]
            [parensail.ui.workbench :as workbench])
  (:import [java.time Duration]))

(defonce ^{:doc "The running interface."} app (atom nil))

(defn registry
  "Every command of the running image by name, with commands that were added live.
  A namespace parensail.commands.SECTION.NAME that defines command adds (NAME)."
  [direct?]
  (commands/registry
   (for [ns (all-ns)
         :let [[_ section id] (re-matches #"parensail\.commands\.([a-z]+)\.([a-z][a-z0-9-]*)" (str (ns-name ns)))
               command (when id (some-> (ns-resolve ns 'command) deref))]
         :when (map? command)]
     (assoc command :name id :section (str/capitalize section)))
   direct?))

(def ^:private restored-messages 16)

(defn- restore-message! [{:keys [screen] :as ui} index {:keys [role content] :as message}]
  (when-not (str/blank? content)
    (if (= role "user")
      ;; A prompt can hold a whole pasted log. An answer is always shown in full:
      ;; what it asks for or proposes comes last.
      (let [{:keys [source truncated?]} (markdown/preview content)]
        (when (seq source) (screen/append! screen :user source))
        (when truncated? (term/note! ui (str "… (recall " index ")"))))
      (do (screen/append! screen :reply content)
          (reset! (:reply screen) content))))
  (term/images! ui message))

(defn- restore-screen! [ui messages]
  ;; Never play back effects, system instructions, tool arguments or hidden
  ;; reasoning. The rest of the journal stays available via (recall n).
  (let [messages (vec messages)
        spoken? (fn [{:keys [role content images skipped?]}]
                  (and (not skipped?) (#{"user" "assistant"} role) (or (seq images) (not (str/blank? content)))))
        start (or (last (take restored-messages (filter #(spoken? (nth messages %)) (range (dec (count messages)) -1 -1)))) 0)]
    (doseq [i (range start (count messages))
            :let [{:keys [role tool_calls skipped?] :as message} (nth messages i)]]
      (when (spoken? message) (restore-message! ui (inc i) message))
      ;; A long chat takes its time, message by message.
      (pulse/stage!)
      (when (and (= "assistant" role) (not skipped?))
        (doseq [cell (history/round-cells tool_calls (take-while #(= "tool" (:role %)) (subvec messages (inc i))))]
          (term/work! ui :step (views/step (update cell :title #(or % "REPL")))))))))

(defn- resume-info [ui {:keys [id state settings]}]
  (let [{:keys [messages pending interrupted?]} @state
        latest (rseq messages)
        request (when interrupted? (or pending (some #(when (= "user" (:role %)) (:content %)) latest)))]
    (restore-screen! ui messages)
    (term/note! ui (str "Resumed " (subs id 0 8) " · fresh REPL" (when interrupted? " · interrupted")))
    (when-let [before (:worked-in @state)]
      (when-not (= before (:workspace settings))
        (let [path (ribbon/path before)]
          (term/note! ui (str "This chat worked in " path " before. (cd " (pr-str path) ") goes back there.")))))
    (when request (term/trace! ui "  Unfinished  " request))))

(defn- load-session!
  "Resets what belongs to the previous conversation."
  [{:keys [ui cells receipt]} {:keys [messages pending state]}]
  (reset! client/attachments
          (attachment/labelled (cond-> messages
                                 pending (conj {:role "user" :content pending :images (:pending-images @state)}))))
  (editor/restore-prompts! (:input ui) messages pending)
  (reset! cells (history/recent-cells messages))
  (reset! receipt {})
  (reset! (:inspector ui) nil))

(defn- change-directory! [{:keys [ui bench cells receipt]} path]
  (if-let [workspace (client/call! :move path)]
    (do (reset! receipt {})
        (reset! cells (history/recent-cells (:messages @client/current)))
        (reset! (:inspector ui) nil)
        ((:workspace! bench))
        (term/note! ui (str "Workspace: " (ribbon/path workspace) " · fresh REPL")))
    (term/message! ui "Already in this workspace.")))

(defn- resume! [{:keys [ui] :as app} selector]
  (let [{:keys [id state settings]} @client/current
        fork? (= :fork selector)]
    (when (and selector (not (:save? settings))) (throw (ex-info "Session history is disabled." {})))
    (let [matches (when (string? selector) (client/call! :find-chat selector))
          target (:id (first matches))]
      (cond
        (and fork? (not (or (:pending @state) (seq (:messages @state))))) (term/note! ui "Nothing to fork yet.")
        (and (string? selector) (not target)) (term/note! ui "No saved session matches that ID or title.")
        (next matches) (do (term/note! ui "Multiple matches. Select one with the arrow keys or use a longer filter.")
                           (term/message! ui (sessions/listing (take 20 matches))))
        (= id target) (term/message! ui "Already in this session.")
        :else
        (let [{:keys [from id]} (client/call! :switch (if fork? :fork target))
              session @client/current]
          (screen/clear! (:screen ui))
          (load-session! app session)
          (cond
            fork? (term/note! ui (str "Forked " (subs from 0 8) " → " (subs id 0 8) " · fresh REPL"))
            target (resume-info ui session)
            :else (term/message! ui "New session.")))))))

(defn- context [{:keys [direct?] :as app}]
  (let [session @client/current]
    (assoc app :session session :settings (:settings session) :registry (registry direct?)
           :busy? (interaction/busy? app)
           :switch! #(resume! app %)
           :change-directory! #(change-directory! app %)
           :start! (fn [label f] (interaction/enqueue! app label :command f)))))

(defn- call! [{:keys [registry busy?] :as context} name args]
  (let [{:keys [lane]} (registry name)]
    (when (and busy? (or (#{:idle :after} lane) (and (seq args) (= lane :setting-idle))))
      (throw (ex-info "Session busy." {})))
    (controls/plain (commands/run! context name args))))

(defn- show! [{:keys [ui registry] :as context} name value]
  (if-let [show (:show (registry name))]
    (show context value)
    (when (some? value) (term/prose! ui (if (string? value) value (pr-str value))))))

(defn- later!
  "Calls a function when neither the agent nor the person evaluates anything."
  [app name args]
  (interaction/enqueue! app (str "(" name ")") :command
                        (fn []
                          (interaction/settle-forms! app)
                          (let [context (assoc (context app) :busy? false)]
                            (show! context name (call! context name args))))))

(defn- waits? [{:keys [registry busy?]} name args]
  (let [{:keys [lane]} (registry name)]
    (and busy? (or (= :after lane) (and (seq args) (= :setting lane))))))

(defn- typed! [{:keys [ui] :as app} name args]
  (let [context (context app)]
    (if (waits? context name args)
      (do (later! app name args) (term/note! ui "Applies after this turn."))
      (show! (assoc context :args args) name (call! context name args)))))

(defn usages
  "The help of each function that controls the application, by name."
  []
  (into {} (map (fn [{:keys [name help] :as command}] [name (str (commands/usage command) " " help)]))
        (vals (registry (:direct? @app)))))

(defn control!
  "A call from code in the REPL. Returns data. One that replaces the REPL waits
  until the evaluation that asks for it has ended."
  [name args]
  (let [app (or @app (throw (ex-info "The interface is not open." {})))
        {:keys [registry] :as context} (context app)
        {:keys [lane]} (registry name)]
    (if (or (#{:idle :after} lane) (and (= :setting-idle lane) (seq args)) (waits? context name args))
      (do (later! app name args) "This runs when the current evaluation has ended.")
      (call! context name args))))

(defn- evaluate! [{:keys [ui] :as app} code]
  (let [{:keys [view value printed problem] :as result} (client/evaluate! code)]
    (when-not (str/blank? printed) (term/message! ui (str/trim-newline printed)))
    (cond view (show! (context app) (subs view (count "app/")) (controls/plain value))
          problem (term/error! ui problem)
          :else (term/message! ui (str "→  " result)))))

(defn- send-now!
  "Sends a draft, if there is one, and all messages that wait. They end the reply
  that the model is writing."
  [{:keys [ui] :as app} line]
  (when-not (str/blank? line)
    (term/echo! ui line)
    (interaction/enqueue! app line :steer #(client/prompt! line)))
  (interaction/send-now! app)
  true)

(defn shortcut!
  "Handles one named key action. Returns true, or text for an empty draft."
  [action]
  (when-let [{:keys [ui cells direct?] :as app} @app]
    (let [screen (:screen ui)
          nav (case action :up :back :down :forward action)]
      (cond
        @(:draft screen) (screen/shortcut! ui action)
        (and (or (not direct?) (#{:back :forward} nav)) (term/inspect! ui @cells nav)) true
        (screen/shortcut! ui action) true
        (= action :escape) (let [unsent (interaction/dequeue! app)]
                             (interaction/end-turn! app)
                             unsent)
        (and (not direct?) (vector? action)) (send-now! app (second action))
        (not direct?)
        (case action
          :chat? true
          :trace (typed! app "trace" ["cycle"])
          :dequeue (when-let [label (interaction/dequeue! app)] (term/refresh! ui) label)
          :effort (do (call! (context app) "effort" ["cycle"]) (term/refresh! ui))
          nil)))))

(defn- send! [app text]
  (interaction/enqueue! app text :steer #(client/prompt! text)))

(defn- submit-line! [{:keys [ui direct?] :as app} input]
  (let [[kind line] (commands/parse input)
        form? (or direct? (= :form kind))
        [name args] (when form? (controls/call line))
        command (when name ((registry direct?) name))]
    (when-not (and (seq args) (:echo-on-run? command)) (term/echo! ui input))
    (cond
      (:beside? command) (interaction/beside! app #(typed! app name args))
      ;; A whole call is the person's own request, so it needs neither the REPL,
      ;; which can be busy or still starting, nor another key.
      command (let [done (interaction/form! app #(typed! app name args))]
                ;; The next line belongs to the session that this one opens.
                (when (#{:idle :setting-idle} (:lane command)) @done))
      form? (interaction/form! app #(evaluate! app line))
      :else (send! app input))
    nil))

(defn submit!
  "Runs one submitted line. Returns :exit at the end of input."
  [app input]
  (cond
    (nil? input) :exit
    (= input ::term/interrupt) (interaction/end-turn! app)
    ;; For a terminal that does not tell Ctrl+Enter from Enter.
    (str/blank? input) (interaction/send-now! app)
    :else (submit-line! app input)))

(defn- lazy-options [load!]
  (let [options (delay
                  (let [result (promise)
                        show #(when-let [{:keys [ui]} @app] (% ui))]
                    (future
                      (try (deliver result (vec (load!)))
                           (catch clojure.lang.ExceptionInfo e
                             (deliver result [])
                             (show #(term/error! % (ex-message e)))))
                      (show term/refresh!))
                    result))]
    #(deref (force options) 0 [])))

(defn- directory-picker []
  (let [active (volatile! nil)]
    (fn [prefix]
      (when-not (= prefix (:prefix @active))
        (vreset! active {:prefix prefix :load (lazy-options #(client/call! :directories prefix))}))
      ((:load @active)))))

(defn suggestions [line]
  (when-let [{:keys [direct? bench recent files directories starters]} @app]
    ;; What helps a new person goes for good with the first character.
    (when-not (or (= "" line) (nil? @starters)) (reset! starters nil))
    (if (= "" line)
      @starters
      (let [{:keys [state skills rules web-results]} @client/current]
        (commands/completions
         (registry direct?) line
         {:skills skills :rules rules :sources @web-results
          :recent #(@recent) :directories #(@directories %)
          :files (when-not direct? #(@files)) :models (:models bench) :model (:model @state)
          :efforts #((:efforts bench) (:model @state))
          :model-details (fn [id]
                           (str (when (= id (:model @state)) "current  ")
                                (when-let [window ((:window bench) id)] (str (ribbon/tokens window) " context"))))})))))

(defn- refresh-files! [{:keys [files]}]
  (reset! files (lazy-options #(client/call! :candidates))))

(defn- refresh-options!
  "One snapshot per editable line, never a directory read on redraw."
  [{:keys [recent directories] :as app}]
  (reset! recent (lazy-options client/chats))
  (reset! directories (directory-picker))
  (refresh-files! app))

;; Messages from the core

(defn event! [event]
  (when-let [{:keys [bench] :as app} @app]
    (case (:type event)
      (:edit :exit) (do (refresh-files! app) ((:workspace! bench)))
      ;; A cell can switch branches without a project command.
      :result ((:workspace! bench))
      :status (when (= "Thinking" (:text event)) ((:discover! bench)))
      nil)
    (case (:type event)
      :goal (interaction/enqueue! app "Goal" :background client/pursue!)
      :peer-message (interaction/enqueue! app "Message from another agent" :background client/receive!)
      :updated (interaction/enqueue! app "Continue after the update" :background client/updated!)
      :continue (do (term/note! (:ui app) "Continuing the task.")
                    (interaction/enqueue! app "Continue" :background
                                          #(client/continue! (some-> (:seconds event) Duration/ofSeconds))))
      :job-ready
      (do (refresh-files! app)
          ((:workspace! bench))
          (interaction/handle-event! app event)
          (when (:wake? event)
            (interaction/enqueue! app (str "Job " (:id event)) :background #(client/wake! (:id event)))))
      (interaction/handle-event! app event))))

(defn input! [text] (when-let [{:keys [ui]} @app] (term/input! ui text)))
(defn size! [{:keys [cols rows]}] (when-let [{:keys [ui]} @app] (term/resize! ui cols rows)))
(defn colors! [colors] (when-let [{:keys [ui]} @app] (term/recolor! ui colors)))
(defn paused! [on?] (when-let [app @app] (interaction/pause! app on?)))
(defn changed! [] (when-let [{:keys [ui]} @app] (term/refresh! ui)))
(defn steer! []
  (when-let [prompt (some-> @app interaction/steer!)]
    (if (str/includes? (if (string? prompt) prompt (:content prompt)) "@")
      (client/call! :attach-files prompt)
      prompt)))

(defn redefined!
  "Applies a new definition to what already runs: the keys and the screen."
  []
  (when-let [{:keys [ui]} @app]
    (term/rebind! ui)
    (term/refresh! ui)))

(defn alive?
  "Draws one frame. Blocks while the editor is stuck, and then no frame proves that the
  interface works."
  []
  (changed!)
  true)

(defn rests?
  "Whether another process can go on from here with the saved chat and the draft."
  []
  (if-let [{:keys [ui] :as app} @app]
    (and (interaction/rests? app) (nil? @(:inspector ui)))
    false))

(defn- read-loop [{:keys [ui] :as app} draft]
  (loop [draft draft]
    (refresh-options! app)
    (let [outcome (try (let [line (term/prompt! ui draft)]
                         ;; No frame follows before the line has run, and it can replace this process.
                         (client/tell! :accepted)
                         (submit! app line))
                       (catch clojure.lang.ExceptionInfo e (term/error! ui (ex-message e))))]
      (if (= :exit outcome)
        (client/call! :finish :exit)
        (recur nil)))))

(defn start!
  "Opens the interface and returns. The session must already be in client/current."
  [{:keys [direct? inline? mouse? colors draft attachments note again? touched? resume welcome message] :as options}]
  (let [terminal (term/virtual 80 24)
        bench (workbench/open {:session client/current :direct? direct? :refresh! #(changed!)
                               :status #(client/call! :git-status %) :catalog #(client/call! :catalog)})
        ui (term/open terminal #(suggestions %) #(shortcut! %) (:view bench)
                      {:inline? inline? :mouse? mouse? :colors colors
                       :paint! #(client/tell! :frame %) :print! #(client/tell! :print %)
                       :copy! #(client/call! :copy %) :repaint! #(client/tell! :repaint)
                       :defect! (fn [^Throwable e] (client/tell! :defect (str (.getSimpleName (class e)) ": " (ex-message e))))})
        new? (and welcome (not touched?) (empty? (:messages @client/current)))
        opened (assoc (interaction/begin ui options) :bench bench :direct? direct?
                      :starters (atom (when new? (for [[text why] (:starters welcome)] [text why {:open text}])))
                      :recent (atom nil) :files (atom nil) :directories (atom nil))
        session @client/current]
    (reset! app opened)
    (load-session! opened session)
    (swap! client/attachments merge attachments)
    ((:workspace! bench))
    (when (and (or resume again?) (not direct?) (seq (:messages session)))
      ((:discover! bench))
      ;; After a restart of this process the session, with its REPL, continues.
      (if (and again? touched?) (restore-screen! ui (:messages session)) (resume-info ui session)))
    (when-let [problem (:problem (:live session))] (term/error! ui problem))
    (when-let [skipped (seq (:skipped (:live session)))]
      (term/note! ui (str "Saved live changes skipped, because the release changed below them: " (str/join ", " skipped))))
    (when note (term/note! ui note))
    (when new? (term/prose! ui (:note welcome)))
    ;; Text from the command line is always for the model, also when it starts with (.
    (when (and message (not again?))
      (term/echo! ui message)
      (send! opened message))
    (doto (Thread. ^Runnable #(read-loop opened draft) "console") .start)
    nil))

;; The registry finds commands among loaded namespaces.
(assert (seq builtins/all))
