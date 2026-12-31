(ns parensail.ui.glass
  "The core's hold on the real terminal. The live image sends rows of text and
  receives keys. It cannot write to the terminal, so it can neither imitate nor
  hide a request for consent, and its keys can never answer one."
  (:require [clojure.string :as str]
            [parensail.ui.approval :as approval]
            [parensail.ui.lines :as lines]
            [parensail.ui.links :as links]
            [parensail.ui.picker :as picker]
            [parensail.ui.theme :as theme]
            [parensail.session.media :as media])
  (:import [java.io Closeable]
           [java.nio.charset StandardCharsets]
           [java.util Base64]
           [java.util.concurrent.locks ReentrantLock]
           [org.jline.terminal Attributes$InputFlag Attributes$LocalFlag Size Terminal Terminal$MouseTracking
            Terminal$Signal Terminal$SignalHandler TerminalBuilder TerminalBuilder$SystemOutput]
           [org.jline.utils AttributedString AttributedStyle Display InfoCmp InfoCmp$Capability NonBlockingReader
            ShutdownHooks ShutdownHooks$Task]))

(def ^:private row-limit 500)
(def ^:private settle-nanos 300000000)
(def ^:private pause-nanos "Who still types a message does not mean the menu." 1000000000)

;; Rows

(defn- clean
  "Keeps colors and styles. Removes every other terminal control."
  ^String [text]
  (str/replace (subs text 0 (min 20000 (count text)))
               #"\u001b\[[0-9;:]*m|[\p{Cc}\u202a-\u202e\u2066-\u2069]"
               (fn [^String found] (if (> (.length found) 1) found ""))))

(defn- row ^AttributedString [text width]
  (let [^AttributedString line (AttributedString/fromAnsi (lines/carry (clean text)) (int 4))]
    (if (> (.columnLength line) width) (.columnSubSequence line 0 width) line)))

(defn- frame? [{:keys [rows cursor dock]}]
  (and (vector? rows) (<= (count rows) row-limit) (every? string? rows)
       (vector? cursor) (= 2 (count cursor)) (every? nat-int? cursor) (nat-int? dock)))

(defn- colored [{:keys [color?]} ^AttributedStyle style text]
  (AttributedString. ^String (lines/carry text) (if color? style AttributedStyle/DEFAULT)))

(def ^:private ^AttributedStyle yellow (.foreground AttributedStyle/DEFAULT AttributedStyle/YELLOW))

(defn colors
  "The text color and background of the terminal, nil while unknown, or false
  when the person wants no color."
  [{:keys [state color?]}]
  (if color?
    (let [{:keys [colors]} @state] (when (= 2 (count colors)) colors))
    false))

(defn- form-rows [{:keys [inline?] :as glass} form {:keys [cols rows]}]
  (let [colors (colors glass)
        shown (picker/rows form (when-not (false? colors) (theme/theme colors)) {:cols cols :height (max 3 (min 16 (- rows 5)))})]
    ;; Above it is the conversation.
    (if (or inline? (< rows 12))
      shown
      (-> shown (update :rows #(into [AttributedString/EMPTY] %)) (update-in [:cursor 1] inc)))))

(defn- panel-rows [glass {:keys [request choices form]} {:keys [cols rows] :as size}]
  (cond
    form (:rows (form-rows glass form size))
    choices (mapv #(colored glass (.bold yellow) %) choices)
    request (let [{:keys [lines controls]} (approval/visible (approval/layout request cols rows) (- cols 2))]
              (-> (mapv #(colored glass yellow (str "  ┃ " (str/replace % #"[\p{Cc}]" " "))) lines)
                  (into (map #(colored glass (.bold yellow) (str "  " %))) controls)))))

(defn- measure [{:keys [^Terminal terminal]}]
  (let [size (.getSize terminal)]
    {:cols (max 2 (.getColumns size)) :rows (max 4 (.getRows size))}))

(defn- front
  "The panel that takes keys. The way out of broken live code comes first."
  [{:keys [recovery panel]}]
  (or recovery panel))

(defn- layout [{:keys [state] :as glass}]
  (let [{:keys [banner] :as now} @state
        panel (front now)
        size (measure glass)
        top (when banner [(colored glass (.faint AttributedStyle/DEFAULT) (str " " banner))])]
    (assoc size :top (vec top) :panel (vec (panel-rows glass panel size)))))

(defn region
  "The size of the part that the live image can fill."
  [glass]
  (let [{:keys [cols rows top panel]} (layout glass)]
    {:cols cols :rows (max 3 (- rows (count top) (count panel)))}))

(defn paint! [{:keys [^Terminal terminal ^Display display lock state inline? left? find-file] :as glass}]
  (locking lock
    (when-not @left?
      (let [{:keys [starting] :as now} @state
            open (front now)
            {:keys [cols rows top panel]} (layout glass)
            ;; It covers a row only until the first frame, so the live image does not
            ;; learn of it as a smaller size.
            top (cond-> top starting (conj (colored glass (.faint AttributedStyle/DEFAULT) (str " " starting))))
            ;; A request or a banner can come before the first frame.
            {lines :rows [x up] :cursor dock :dock} (or (:frame @state) {:rows [] :cursor [0 0] :dock 0})
            width (dec cols)
            space (max 0 (- rows (count top) (count panel)))
            lines (mapv #(row % width) (take-last space lines))
            dock (min dock (count lines))
            head (- (count lines) dock)
            content (subvec lines 0 head)
            ;; JLine's partial diffs can split an OSC 8 pair. Grapheme mode redraws whole rows.
            conversation (if (and find-file (.getGraphemeClusterMode terminal))
                           (mapv links/mark content (links/find-all find-file content))
                           content)
            blank (when-not inline? (repeat (- space (count lines)) AttributedString/EMPTY))
            fit (map (fn [^AttributedString line]
                       (if (> (.columnLength line) width) (.columnSubSequence line 0 width) line)))
            all (-> (into [] fit top)
                    (into blank) (into conversation)
                    (into fit panel)
                    (into (subvec lines head)))
            cursor-row (max 0 (- (count all) 1 (min up (max 0 (dec (count lines))))))
            [x cursor-row] (if-let [form (:form open)]
                             (let [{[x y] :cursor} (form-rows glass form {:cols cols :rows rows})]
                               [x (+ (- (count all) dock (count panel)) y)])
                             [x cursor-row])]
        ;; Terminals disagree on the width of some characters, so a live row can
        ;; spill onto the next one. Then draw the panel again, over it.
        (when (and open (not inline?)) (.clear display))
        (.resize display (Size. cols rows))
        (.update display all (.cursorPos (Size. cols rows) cursor-row (min x width)))
        ;; Its keys count some time after the person can see it, not before.
        (when (and open (not (:since open)))
          (swap! state update (if (identical? open (:recovery @state)) :recovery :panel)
                 #(when % (assoc % :since (System/nanoTime)))))))))

(defn frame! [{:keys [state] :as glass} frame]
  (when-not (frame? frame) (throw (ex-info "The live image sent an invalid frame." {})))
  (swap! state #(-> % (dissoc :starting) (assoc :frame (select-keys frame [:rows :cursor :dock]))))
  (paint! glass))

(defn starting!
  "Shows that the interface starts, until its first frame."
  [{:keys [state] :as glass}]
  (swap! state assoc :starting "Starting…")
  (paint! glass))

(defn stage!
  "Shows how far the start is. Returns before that is painted, because a slow terminal
  must not hold up what the live image sends."
  [{:keys [state] :as glass} text]
  (when (:starting (swap! state #(cond-> % (:starting %) (assoc :starting (str "Starting… " text)))))
    (Thread/startVirtualThread #(paint! glass))))

(defn print!
  "Inline mode only: puts finished text into the terminal's own scrollback. Text
  that arrives while a panel is open waits, so that it cannot push it away."
  [{:keys [^Terminal terminal ^Display display lock state inline? left?] :as glass} text]
  (when inline?
    (locking lock
      (cond
        @left? nil
        (front @state) (let [text (str text)
                             text (subs text 0 (min 100000 (count text)))]
                         (swap! state update :held (fn [held] (vec (take-last 200 (conj (vec held) text))))))
        :else (do (.update display [] 0)
                  (doseq [line (str/split (str text) #"\n" -1)]
                    (.println (.writer terminal)
                              ^String (lines/draw (.toAnsi ^AttributedString (AttributedString/fromAnsi (lines/carry (clean line)) (int 4)) terminal))))
                  (.flush terminal)))))
  (paint! glass))

(defn- release-held! [{:keys [state lock] :as glass}]
  (locking lock
    (when-not (front @state)
      (let [[{:keys [held]}] (swap-vals! state dissoc :held)]
        (when (seq held) (print! glass (str/join "\n" held)))))))

(defn repaint! [{:keys [^Display display lock inline?] :as glass}]
  (locking lock (when-not inline? (.clear display)))
  (paint! glass))

;; What the terminal shows outside the screen

(def ^:private marks
  "What stands before the name in the tab of a terminal that cannot show a status."
  {"working" "● " "blocked" "? " "done" "✓ " "error" "✗ "})

(def ^:private calls {"blocked" "Needs you" "done" "Done" "error" "Failed"})

(defn- one-line ^String [text limit]
  (let [text (str/trim (str/replace (str text) #"[\s\p{C}]+" " "))]
    (subs text 0 (min limit (count text)))))

(defn- base64 ^String [^bytes data] (.encodeToString (Base64/getEncoder) data))

(defn- report
  "A report of the Program Status Protocol, revision 0.4, which allows 2048 bytes of text."
  [{:keys [state kind text]}]
  (let [text (one-line text 500)]
    (str "\033]7501;state=" state (when kind (str ":kind=" kind)) ":app=parensail"
         (when (seq text) (str ":msg=" (base64 (.getBytes text StandardCharsets/UTF_8)))) "\033\\")))

(defn- announce! [{:keys [^Terminal terminal lock left? state]}]
  (locking lock
    (let [{:keys [status reports? announced]} @state]
      (when (and status (not @left?))
        (let [title (str/replace (str (:title status)) #"[\p{C}]" "")
              now {:title (str "\033]2;" (when-not reports? (marks (:state status))) title "\033\\")
                   :report (when reports? (report status))}]
          (swap! state assoc :announced now)
          (doseq [part [:title :report] :when (not= (part now) (part announced))]
            (.write (.writer terminal) (str (part now))))
          (.flush terminal))))))

(defn status!
  "Names the terminal's tab or window with :title, and shows the :state of the program:
  idle, working, blocked with a :kind, done or error. :text says why. A terminal that
  knows the Program Status Protocol gets them as they are, and others a mark in the name.
  A person who looks elsewhere gets a notification when the program starts to wait."
  [{:keys [^Terminal terminal lock left? state] :as glass} status]
  (let [[{before :status :keys [away?]}] (swap-vals! state assoc :status status)
        call (calls (:state status))]
    (announce! glass)
    (when (and away? call (not= (:state before) (:state status)))
      (locking lock
        (when-not @left?
          ;; Text that starts with a digit can be another command of OSC 9.
          (.write (.writer terminal) (str "\033]9;" call ": " (one-line (:text status) 200) "\033\\"))
          (.flush terminal))))))

(defn copy!
  "Asks the terminal to put text on the clipboard. Returns what to tell the user.
  This is a write request: nothing here can read the clipboard."
  [{:keys [^Terminal terminal lock left?]} text]
  (if (str/blank? text)
    "Nothing to copy"
    ;; Raw text can hold escapes that would end a bracketed paste in a shell.
    (let [^String text (str/replace text #"[\p{Cc}&&[^\n\t]]|[\u202a-\u202e\u2066-\u2069]" "")
          bytes (.getBytes text StandardCharsets/UTF_8)]
      (if (> (alength bytes) 74000)
        "Too long for terminal copy"
        (do (locking lock
              (when-not @left?
                (.write (.writer terminal) (str "\033]52;c;" (base64 bytes) "\007"))
                (.flush terminal)))
            "Copy sent to terminal")))))

;; Panels: consent and recovery

(defn- resized! [{:keys [on-size] :as glass}]
  (on-size (region glass))
  (paint! glass))

(defn banner! [{:keys [state] :as glass} text]
  (when-not (= text (:banner @state))
    (swap! state assoc :banner text)
    (resized! glass)))

(defn- show! [{:keys [state lock] :as glass} panel]
  ;; Output that is being printed must not cover the time until the first paint.
  (locking lock (swap! state assoc :panel panel))
  (resized! glass))

(defn- hide! [{:keys [state] :as glass} panel]
  (let [[before] (swap-vals! state #(if (= (:decision panel) (get-in % [:panel :decision])) (dissoc % :panel) %))]
    (when (= (:decision panel) (get-in before [:panel :decision]))
      (release-held! glass)
      (resized! glass))))

(defn ask!
  "Shows action and waits for the person's key. Returns true, false, :session or :project."
  [{:keys [^ReentrantLock asking on-pause] :as glass} action]
  (.lockInterruptibly asking)
  (let [decision (promise)
        panel {:request (approval/panel action) :action action :decision decision :id (str (random-uuid))}]
    (try
      ;; First, because the live image can withdraw the request as soon as it hears of it.
      (show! glass panel)
      (on-pause true)
      (case @decision
        :redirect (throw (ex-info "Not run. The user redirected the task." {:redirected true}))
        :skip (throw (ex-info "Skipped by the user. Continue without this action." {}))
        false (if (:operator? action) (throw (ex-info "Page read declined." {})) false)
        @decision)
      (finally
        (hide! glass panel)
        (on-pause false)
        (.unlock asking)))))

(defn end-form!
  "Ends the form in front as the person would with Ctrl+C. For a terminal that is gone."
  [{:keys [state]}]
  (some-> @state :panel :decision (deliver :stop)))

(defn- form! [{:keys [state] :as glass} panel form]
  (let [decision (promise)]
    (swap! state assoc :panel (assoc panel :form form :decision decision))
    (resized! glass)
    decision))

(defn converse!
  "Calls f with the functions of a conversation in a panel, which takes all keys until
  f ends: :form! shows a form of `picker` and returns its outcome, and :during! shows a
  text and runs a function meanwhile, which gets a function to change the text. It
  returns the value in a vector, or :back or :stop if the person ends the wait."
  [{:keys [^ReentrantLock asking state] :as glass} f]
  (.lockInterruptibly asking)
  (let [panel {:conversation (Object.)}]
    (try
      (f {:form! (fn [form] @(form! glass panel form))
          :during! (fn [text run!]
                     (let [decision (form! glass panel {:title text :busy "…"})
                           change! (fn [change]
                                     (swap! state update :panel #(cond-> % (= decision (:decision %)) (update :form merge change)))
                                     (resized! glass))
                           work (Thread/startVirtualThread
                                 (bound-fn [] (deliver decision (try [(run! change!)] (catch Throwable e {:error e})))))
                           outcome (try @decision (finally (when-not (realized? decision) (.interrupt work))))]
                       (when (keyword? outcome) (.interrupt work))
                       (if-let [error (:error outcome)] (throw error) outcome)))})
      (finally
        (swap! state #(if (identical? (:conversation panel) (get-in % [:panel :conversation])) (dissoc % :panel) %))
        (release-held! glass)
        (resized! glass)
        (.unlock asking)))))

(defn- waiting "The panel of the request that waits for the person now, or nil." [{:keys [state]}]
  (let [{:keys [panel]} @state] (when (:request panel) panel)))

(defn asked
  "The :id and :action of the request that waits for the person now, or nil."
  [glass]
  (some-> (waiting glass) (select-keys [:id :action])))

(defn answer!
  "Gives the answer of the person that came from another screen. It is true for once, or
  false. Returns whether the request with this ID was still open."
  [glass id allow?]
  (let [{:keys [decision] open :id} (waiting glass)]
    (boolean (and id (= id open) (deliver decision (true? allow?))))))

(defn withdraw!
  "Ends the pending request without consent. The live image can call this."
  [glass answer]
  (when-let [{:keys [action decision]} (waiting glass)]
    (when (and (#{:redirect :skip} answer) (not (:operator? action)))
      (deliver decision answer)))
  nil)

(defn offer-recovery! [{:keys [state on-recover] :as glass} modified?]
  (when-not (:recovery @state)
    (let [decision (promise)]
      (swap! state assoc :recovery
             {:decision decision
              :choices (cond-> [" Restart Parensail's live code? The conversation stays."]
                         modified? (conj "  r  last version that completed a turn    b  release without live changes    Esc  cancel")
                         (not modified?) (conj "  r  restart    Esc  cancel"))})
      (paint! glass)
      (Thread/startVirtualThread
       (fn []
         (let [choice @decision]
           ;; A request below it was hidden. Its keys count again only later.
           (swap! state #(cond-> (dissoc % :recovery) (:panel %) (update :panel dissoc :since)))
           (release-held! glass)
           (resized! glass)
           (when choice (on-recover choice))))))))

(defn recent-key?
  "Whether the person typed something in the last seconds."
  [{:keys [state]}]
  (when-let [typed (:typed @state)] (< (- (System/nanoTime) typed) 5000000000)))

;; Keys

(def ^:private color-reply
  #"\u001b\](1[01]);rgb:(\p{XDigit}{2})\p{XDigit}{0,2}/(\p{XDigit}{2})\p{XDigit}{0,2}/(\p{XDigit}{2})\p{XDigit}{0,2}(?:\u0007|\u001b\\)")

(def ^:private reply
  "What the terminal says by itself: an answer to the core, that the person looks at it
  (I) or elsewhere (O), or that it is light or dark now (997). No key sends it."
  #"\u001b\]\d+;[^\u0007\u001b]{0,1000}(?:\u0007|\u001b\\)|\u001b\[[IO]|\u001b\[\?997;\d+n")

(def ^:private tokens
  #"(?s)\u001b\]\d+;[^\u0007\u001b]{0,1000}(?:\u0007|\u001b\\)|\u001b\[200~|\u001b\[201~|\u001b\[<\d+;\d+;\d+[Mm]|\u001b\[\??[0-9;:]*[A-Za-z~]|\u001bO.|\u001b[^\u001b\[\]O]|.")

(defn- change-request! [{:keys [state] :as glass} f]
  (swap! state update :panel #(cond-> % (:request %) (-> (update :request f) (assoc :ready? true))))
  (paint! glass))

(defn- request-key!
  "Takes a key for the request in front. Returns what is not for it, such as the mouse."
  [{:keys [state] :as glass} {:keys [request decision since ready?]} token]
  (let [{:keys [cols rows]} (measure glass)
        chosen (approval/answer request token)
        older? (fn [then nanos] (> (- (System/nanoTime) then) nanos))]
    (cond
      ;; A key pressed as the request appears, or within a word, was meant for the draft.
      (not (or ready? (and since (older? since settle-nanos) (if-let [drafted (:drafted @state)] (older? drafted pause-nanos) true)))) token
      chosen (do (deliver decision (:answer chosen)) nil)
      (#{"\u001b[A" "\u001bOA"} token) (do (change-request! glass #(approval/choose % -1)) nil)
      (#{"\u001b[B" "\u001bOB"} token) (do (change-request! glass #(approval/choose % 1)) nil)
      (and (#{"\u001b[5~" "\u001b[6~"} token) (pos? (:end (approval/layout request cols rows) 0)))
      (do (change-request! glass #(approval/move (approval/layout % cols rows) (if (= "\u001b[5~" token) :back :forward))) nil)
      ;; Other letters mean nothing here, and must not go into the draft unseen.
      (re-matches #"[^\p{Cc}]" token) nil
      :else token)))

(defn- relative
  "A mouse report with the row counted inside the live image's part, or nil for
  a report on the core's own rows."
  [{:keys [state] :as glass} token]
  (when-let [[_ button x y end] (re-matches #"\u001b\[<(\d+);(\d+);(\d+)([Mm])" token)]
    (let [{:keys [rows top panel]} (layout glass)
          y (- (parse-long y) (count top))
          dock (min (get-in @state [:frame :dock] 0) (count (get-in @state [:frame :rows])))
          panel-start (- rows (count top) (count panel) dock)
          y (cond (<= y panel-start) y (<= y (+ panel-start (count panel))) 0 :else (- y (count panel)))]
      (if (pos? y) (str "\u001b[<" button ";" x ";" y end) ""))))

(defn- color!
  "Keeps a color that the terminal reported. The live image gets both or none."
  [{:keys [state on-colors]} [_ code & channels]]
  (let [rgb (Long/parseLong (str/join channels) 16)
        {:keys [colors]} (swap! state assoc-in [:colors (if (= "10" code) :fg :bg)] rgb)]
    (when (and on-colors (= 2 (count colors))) (on-colors colors))))

(defn- ask-colors! [{:keys [^Terminal terminal color? lock left?]}]
  (when color?
    (locking lock
      (when-not @left?
        (.write (.writer terminal) "\033]10;?\033\\\033]11;?\033\\")
        (.flush terminal)))))

(defn- answered! [{:keys [state] :as glass} reply]
  (cond
    (#{"\u001b[I" "\u001b[O"} reply) (swap! state assoc :away? (= "\u001b[O" reply))
    ;; Without the old ones, nobody gets a new text color with the background before it.
    (str/starts-with? reply "\u001b[?997;") (do (swap! state dissoc :colors)
                                                (ask-colors! glass))
    (re-find #"\A\u001b\]7501;\s*\?" reply) (do (swap! state assoc :reports? true)
                                                (announce! glass))
    :else (some->> (re-matches color-reply reply) (color! glass)))
  nil)

(defn- handle! [{:keys [state on-reset] :as glass} token]
  (let [{:keys [request choices decision] :as panel} (front @state)]
    (cond
      ;; An answer of the terminal, not a key. An odd one is dropped.
      (re-matches reply token) (answered! glass token)
      (= "\u001c" token) (do (on-reset) nil)
      choices (do (case token
                    "r" (deliver decision :last)
                    "b" (deliver decision :release)
                    "\u001b" (deliver decision false)
                    nil)
                  nil)
      :else (when-let [token (if request (request-key! glass panel token) token)]
              (or (relative glass token) token)))))

(defn- answer-form!
  "Gives keys to the form in front. The rest of the terminal gets none of them."
  [{:keys [state on-reset] :as glass} text]
  (let [text (str/replace text reply (fn [found] (answered! glass found) ""))]
    (when (seq text) (swap! state assoc :typed (System/nanoTime)))
    (when-let [address (when (= "c" text) (get-in @state [:panel :form :copy]))]
      (let [answer (copy! glass address)] (swap! state update :panel assoc-in [:form :hint] answer)))
    (if (str/includes? text "\u001c")
      (on-reset)
      (let [change #(if (:form (front %)) (update-in % [:panel :form] picker/type-text text) %)
            {:keys [panel]} (swap! state change)
            {:keys [outcome]} (:form panel)]
        (if outcome
          (deliver (:decision panel) outcome)
          (paint! glass))))))

(def ^:private paste-start "\u001b[200~")
(def ^:private paste-end "\u001b[201~")
(def ^:private path-limit 4096)

(defn- cut-end
  "How many of the last characters of text can be the start of a paste's end."
  [^String text]
  (or (some #(when (.endsWith text (subs paste-end 0 %)) %) (range (dec (count paste-end)) 0 -1)) 0))

(defn- typed-elsewhere!
  "Takes the core's own keys out of terminal input. Sends the rest to the image.
  Pasted text is never a key. With :on-attach, Ctrl+V and a paste that is only
  file paths go there instead. Nothing else in the core can name such a file."
  [{:keys [paste? held cut on-input on-attach state] :as glass} text]
  (when (seq (str/replace text reply ""))
    (swap! state assoc :typed (System/nanoTime)))
  (let [text (str @cut text)
        ;; One read can end within the mark that ends a paste.
        start (str/last-index-of text paste-start)
        end (str/last-index-of text paste-end)
        pasting? (if (or start end) (> (or start -1) (or end -1)) @paste?)
        at (- (count text) (long (if pasting? (cut-end text) 0)))
        _ (vreset! cut (subs text at))
        text (subs text 0 at)
        rest (StringBuilder.)
        send! (fn []
                (when (pos? (.length rest)) (on-input (str rest)))
                (.setLength rest 0))
        ;; A short paste waits for its end, as in the editor, which also shows it only then.
        release! (fn []
                   (when-let [^StringBuilder waiting @held]
                     (.append rest ^String paste-start)
                     (.append rest waiting)
                     (vreset! held nil)))]
    (doseq [^String token (re-seq tokens text)]
      (cond
        (= token paste-start)
        (do (release!)
            (vreset! paste? true)
            (if on-attach (vreset! held (StringBuilder.)) (.append rest token)))

        (= token paste-end)
        (let [content (some-> @held str)
              paths (when content (media/paths content))]
          (vreset! paste? false)
          (if paths
            (do (vreset! held nil) (send!) (on-attach {:paths paths :text content}))
            (do (release!) (.append rest token))))

        @paste?
        (if-let [^StringBuilder waiting @held]
          (do (.append waiting token)
              (when (> (.length waiting) (long path-limit)) (release!)))
          (.append rest token))

        :else
        (when-let [^String kept (handle! glass token)]
          (when (re-matches #"[^\p{Cc}]|\u007f" kept) (swap! state assoc :drafted (System/nanoTime)))
          (if (and on-attach (= "\u0016" kept))
            (do (send!) (on-attach {:clipboard? true}))
            (.append rest kept)))))
    (send!)))

(defn typed!
  "Handles input of the terminal. A form in front gets all of it."
  [{:keys [state] :as glass} text]
  (if (:form (front @state))
    (answer-form! glass text)
    (typed-elsewhere! glass text)))

(defn- read-keys! [{:keys [^Terminal terminal left?] :as glass} on-end]
  (let [^NonBlockingReader reader (.reader terminal)
        text (StringBuilder.)]
    (loop []
      ;; An untimed read holds the lock that closing the terminal needs. A timed
      ;; read releases it while it waits.
      (let [c (.read reader 1000)]
        (cond
          (or @left? (= c NonBlockingReader/EOF)) nil
          (neg? c) (recur)
          :else
          (do
            (.append text (char c))
          ;; A chord arrives in one burst. A lone Escape waits a little longer.
            (loop []
              (let [n (.length text)]
                ;; Leave the rest of a long paste in the reader.
                (when (< n 65536)
                  (let [c (.read reader (long (if (re-find #"\u001b(?:\[\??[0-9;]*|\][0-9]*(?:;[^\u0007\u001b]*\u001b?)?)?$" (.substring text (max 0 (- n 256)))) 40 1)))]
                    (when (>= c 0) (.append text (char c)) (recur))))))
            (let [batch (str text)]
              (.setLength text 0)
              (typed! glass batch))
            (recur)))))
    (on-end)))

;; Lifetime

(defn- colors? [] (nil? (System/getenv "NO_COLOR")))

(defn open
  "Wraps an open terminal. The callbacks receive input, sizes and decisions."
  [^Terminal terminal {:keys [inline? mouse? on-input on-attach on-size on-pause on-recover on-reset on-colors find-file]}]
  {:terminal terminal :display (Display. (lines/terminal terminal) (not inline?)) :inline? inline? :mouse? mouse? :color? (colors?)
   :lock (Object.) :left? (volatile! false) :paste? (volatile! false) :held (volatile! nil) :cut (volatile! "") :state (atom {})
   :asking (ReentrantLock. true) :on-input on-input :on-attach on-attach :on-size on-size :on-pause on-pause :on-recover on-recover
   :on-reset on-reset :on-colors on-colors :find-file find-file})

(defn able?
  "Whether the terminal can show a chat or a form. The type dumb cannot move its cursor."
  []
  (not (contains? #{nil "" "dumb" "unknown"} (System/getenv "TERM"))))

(defn supported? [^Terminal terminal]
  (every? #(.getStringCapability terminal %)
          [InfoCmp$Capability/enter_ca_mode InfoCmp$Capability/exit_ca_mode
           InfoCmp$Capability/cursor_address InfoCmp$Capability/clear_screen]))

(defn enter! [{:keys [^Terminal terminal inline? mouse? color?] :as glass}]
  (.enterRawMode terminal)
  ;; Every key belongs to this reader: Ctrl+C, Ctrl+\, Ctrl+Y and Ctrl+Q too.
  (let [attributes (.getAttributes terminal)]
    (doseq [flag [Attributes$LocalFlag/ISIG Attributes$LocalFlag/IEXTEN]] (.setLocalFlag attributes flag false))
    (doseq [flag [Attributes$InputFlag/IXON Attributes$InputFlag/ICRNL Attributes$InputFlag/INLCR]]
      (.setInputFlag attributes flag false))
    (.setAttributes terminal attributes))
  (when-not inline? (.puts terminal InfoCmp$Capability/enter_ca_mode (object-array 0)))
  ;; Native selection needs mouse reports off, also after another program died
  ;; with them on. Terminals then send wheel turns as arrow keys here, which
  ;; would replace the draft with old prompts. Save that setting and stop it.
  (.trackMouse terminal (if (and mouse? (not inline?)) Terminal$MouseTracking/Button Terminal$MouseTracking/Off))
  ;; The terminal keeps the title of the shell until the end.
  ;; The last modes tell Ctrl+Enter from Enter, and when the person looks elsewhere,
  ;; where the terminal knows it.
  (.write (.writer terminal) "\033[22;2t\033[?1007s\033[?1007l\033[?2004h\033[>4;1m\033[?1004h")
  ;; Ask whether the terminal shows a program status, and for the text color and
  ;; background. The answers come in as input, so nothing waits for a terminal that has none.
  (.write (.writer terminal) "\033]7501;?\033\\")
  ;; It also says when it changes from light to dark, where it knows that mode.
  (when color? (.write (.writer terminal) "\033[?2031h"))
  (.flush terminal)
  (ask-colors! glass))

(defn leave! [{:keys [^Terminal terminal ^Display display lock left? inline? state]}]
  ;; On SIGTERM this runs beside the painter. Nothing may paint on the shell's
  ;; screen or restart mouse reports afterwards.
  (locking lock
    (when-not @left?
      (when inline? (.update display [] 0))
      (vreset! left? true)
      (.trackMouse terminal Terminal$MouseTracking/Off)
      (when (:reports? @state) (.write (.writer terminal) "\033]7501;state=clear\033\\"))
      ;; Without support for saved modes, "on" is the default in such terminals.
      (.write (.writer terminal) "\033[?2031l\033[?1004l\033[>4m\033[?2004l\033[?1007h\033[?1007r\033]2;\033\\\033[23;2t")
      (.puts terminal InfoCmp$Capability/keypad_local (object-array 0))
      (when-not inline? (.puts terminal InfoCmp$Capability/exit_ca_mode (object-array 0)))
      (.flush terminal))))

(defn start! [{:keys [^Terminal terminal] :as glass} on-end]
  (enter! glass)
  (.handle terminal Terminal$Signal/WINCH (reify Terminal$SignalHandler (handle [_ _] (resized! glass))))
  (doto (Thread. ^Runnable #(try (read-keys! glass on-end) (catch Exception _ (on-end))) "terminal-keys")
    (.setDaemon true) .start))

(defn- typed-ahead!
  "Takes what the person typed while the program was loading. Until now the terminal
  has collected it as a line, in which Enter is a line feed."
  [^Terminal terminal]
  (let [before (.enterRawMode terminal)
        ^NonBlockingReader reader (.reader terminal)
        text (StringBuilder.)]
    (try
      ;; The system has the keys already, but the first read starts a thread to get them.
      (loop [ms 50]
        (let [c (.read reader ms)]
          (when (and (>= c 0) (< (.length text) 65536))
            (.append text (char c))
            (recur 5))))
      (finally (.setAttributes terminal before)))
    (str/replace (str text) "\n" "\r")))

(defn type-ahead!
  "Handles what connect found as if it was typed now. A conversation wants it. A form
  does not, because the person had not seen its question."
  [{:keys [ahead] :as glass}]
  (when (seq ahead) (typed! glass ahead)))

(defn connect
  "Opens the system terminal. Closing the result restores the shell's screen."
  [{:keys [inline?] :as options}]
  (when-not (able?)
    (throw (ex-info (str "This terminal cannot show a chat, because it cannot move its cursor (TERM is dumb or not set)."
                         " Use another terminal, or give the prompt on the command line: parensail \"Explain this project\"") {})))
  (when-let [type (System/getenv "TERM")]
    (when (str/starts-with? type "xterm-")
      (InfoCmp/setDefaultInfoCmp type ^String (InfoCmp/getDefaultInfoCmp "xterm-256color"))))
  ;; Register *before* TerminalBuilder registers its own closer. On shutdown
  ;; the alternate screen must be left while the terminal is still open.
  (let [active (atom nil)
        hook (ShutdownHooks/add (reify ShutdownHooks$Task
                                  (run [_] (when-let [glass (first (reset-vals! active nil))] (leave! glass)))))]
    (try
      (let [terminal (-> (TerminalBuilder/builder) (.system true)
                         (.systemOutput TerminalBuilder$SystemOutput/SysErrOrSysOut)
                         (.nativeSignals true) (.dumb false)
                         ;; JLine asks the terminal how it draws emoji, and throws away
                         ;; keys while it waits for the answer. So the keys come first.
                         (.graphemeCluster false) .build)
            ahead (typed-ahead! terminal)
            _ (when (.supportsGraphemeClusterMode terminal) (.setGraphemeClusterMode terminal true false))
            glass (assoc (open terminal (assoc options :inline? (or inline? (not (supported? terminal))))) :ahead ahead)]
        (reset! active glass)
        (assoc glass :close! (fn []
                               (when @active
                                 (try (.run hook)
                                      (finally (ShutdownHooks/remove hook) (.close ^Closeable terminal)))))))
      (catch Throwable t (ShutdownHooks/remove hook) (throw t)))))
