(ns parensail.ui.glass-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [support.emulator :refer [at await! copied drag highlighted right shown with-screen]]
            [parensail.ui.client :as client]
            [parensail.ui.glass :as glass]
            [parensail.protocol.link :as link]
            [parensail.ui.links :as links]
            [parensail.ui.screen :as screen]
            [parensail.ui.terminal :as terminal])
  (:import [java.io OutputStream]
           [java.nio.charset StandardCharsets]
           [java.util Base64]
           [org.jline.terminal Size]
           [org.jline.terminal.impl LineDisciplineTerminal]))

(defn- asking
  "Starts a request and waits until it accepts keys."
  [{:keys [glass] :as app} action]
  (let [answer (future (try (glass/ask! glass action)
                            (catch clojure.lang.ExceptionInfo e (if (:redirected (ex-data e)) :redirected (ex-message e)))))]
    (is (await! #(str/includes? (shown app) "› y   Yes")))
    (Thread/sleep 350)
    answer))

(def ^:private host {:outside-sandbox ["/bin/echo" "hello"]})

(deftest only-a-key-from-the-terminal-answers-a-request-and-the-draft-stays
  (with-screen {}
    (fn [{:keys [glass ui send!] :as app}]
      (let [line (future (terminal/prompt! ui))
            _ (send! "aZ")
            answer (asking app host)]
        ;; Who still types a message does not mean the menu.
        (send! "y")
        (is (= :waiting (deref answer 1100 :waiting)))
        ;; What live code can send: input for itself, frames and a withdrawal.
        (terminal/input! ui "y")
        (glass/frame! glass {:rows ["y pressed \033[2J"] :cursor [0 0] :dock 0})
        (doseq [forged [true :session "yes" nil]] (glass/withdraw! glass forged))
        (is (= :waiting (deref answer 200 :waiting)))
        (is (str/includes? (shown app) "Run on host: /bin/echo hello"))
        (testing "pasted text is not a key"
          (send! "\033[200~y\033[201~")
          (is (= :waiting (deref answer 200 :waiting))))
        (send! "xy")
        (is (true? (deref answer 3000 :timeout)))
        (is (not (str/includes? (shown app) "n   No")))
        (send! "\033[D\033[D\025kept\r")
        (is (= "kept" (deref line 3000 :timeout)))))))

(deftest a-key-pressed-as-the-request-appears-does-not-consent
  (with-screen {}
    (fn [{:keys [glass send!] :as app}]
      (let [answer (future (glass/ask! glass host))]
        (is (await! #(some? (:panel @(:state glass)))))
        (send! "y")
        (is (= :waiting (deref answer 1100 :waiting)))
        (send! "n")
        (is (false? (deref answer 3000 :timeout)))
        (is (not (str/includes? (shown app) "n   No")))))))

(deftest a-grant-for-the-session-needs-an-action-that-allows-one
  (with-screen {}
    (fn [{:keys [send!] :as app}]
      (let [answer (asking app {:cell "(+ 1 2)"})]
        (send! "ap")
        (is (= :waiting (deref answer 200 :waiting)))
        (send! "\r")
        (is (true? (deref answer 3000 :timeout))))
      (let [answer (asking app {:outside-sandbox ["/bin/sh" "-c" "ls > files"]})]
        ;; No rule can name a line that writes a file.
        (send! "p")
        (is (= :waiting (deref answer 200 :waiting)))
        (send! "a")
        (is (= :session (deref answer 3000 :timeout))))
      (let [answer (asking app {:outside-sandbox ["gh" "pr" "create"]})]
        (is (str/includes? (str/replace (shown app) #"\s+" " ") "for Bash(gh pr *) in this project"))
        (send! "\033[B\033[B")
        (is (await! #(str/includes? (shown app) "› p")))
        (send! "\r")
        (is (= :project (deref answer 3000 :timeout))))
      (let [answer (asking app host)]
        (send! "\033")
        (is (false? (deref answer 3000 :timeout)))))))

(deftest a-correction-ends-a-model-request-but-not-one-that-the-person-made
  (with-screen {}
    (fn [{:keys [glass send!] :as app}]
      (let [answer (asking app {:cell "(+ 1 2)"})]
        (glass/withdraw! glass :redirect)
        (is (= :redirected (deref answer 3000 :timeout))))
      (let [answer (asking app {:operator? true :GET "https://example.org/"})]
        (glass/withdraw! glass :redirect)
        (is (= :waiting (deref answer 200 :waiting)))
        (send! "y")
        (is (true? (deref answer 3000 :timeout)))))))

(deftest live-rows-cannot-carry-terminal-controls
  (with-screen {}
    (fn [{:keys [glass sent]}]
      (let [before (count (sent))]
        (glass/frame! glass {:rows ["a\033]52;c;eA==\007b\033[?1049lc\033[1;1Hd \033[31mred"] :cursor [0 0] :dock 0})
        (let [painted (subs (sent) before)]
          (is (not (re-find #"\033\]|\033\[\?1049" painted)))
          (is (re-find #"\033\[[0-9;]*31m" painted))))
      (is (thrown? clojure.lang.ExceptionInfo (glass/frame! glass {:rows "text" :cursor nil}))))))

(deftest a-request-during-a-selection-stays-readable-and-keeps-the-selected-text
  (with-screen {}
    (fn [{:keys [ui send!] :as app}]
      (screen/append! (:screen ui) :styled (str/join "\n" (map #(str "entry " %) (range 30))))
      (let [line (future (terminal/prompt! ui))]
        (is (await! #(str/includes? (shown app) "entry 29")))
        (send! (drag (at app "entry 27") (right (at app "entry 28") 7)))
        (is (await! #(= ["entry 27" "entry 28"] (highlighted app))))
        (let [answer (asking app {:cell "(spit \"a\" 1)"})]
          (is (str/includes? (shown app) "(spit \"a\" 1)"))
          (send! "\033c")
          (is (await! #(= ["entry 27\nentry 28"] (copied app))))
          (testing "the mouse still points at the row under it"
            (send! (drag (at app "entry 28") (right (at app "entry 28") 4)))
            (is (await! #(= ["entry"] (highlighted app)))))
          (send! "n")
          (is (false? (deref answer 3000 :timeout))))
        (send! "\r")
        (is (= "" (deref line 3000 :timeout)))))))

(deftest a-pause-of-the-computer-does-not-make-escape-of-an-alt-key
  (let [slow (fn [cols rows]
               (doto (proxy [LineDisciplineTerminal] ["slow" "xterm-256color" (OutputStream/nullOutputStream) StandardCharsets/UTF_8]
                       (doProcessInputByte [c]
                         (let [this ^LineDisciplineTerminal this
                               flush? (proxy-super doProcessInputByte c)]
                           (when (= 27 c) (Thread/sleep 300))
                           flush?)))
                 (.setSize (Size. cols rows))))]
    (with-redefs [terminal/virtual slow]
      (with-screen {}
        (fn [{:keys [ui send! unhandled] :as app}]
          (screen/append! (:screen ui) :styled "entry")
          (reset! (:reply (:screen ui)) "the answer")
          (let [line (future (terminal/prompt! ui))]
            (is (await! #(str/includes? (shown app) "entry")))
            (send! "\033c")
            (is (await! #(= ["the answer"] (copied app))))
            (is (not-any? #{:escape} @unhandled))
            (send! "\r")
            (is (= "" (deref line 3000 :timeout)))))))))

(deftest the-way-to-recover-stays-in-front-of-requests
  (with-screen {}
    (fn [{:keys [glass send!] :as app}]
      (let [recovered (promise)
            glass (assoc glass :on-recover #(deliver recovered %))
            answer (future (glass/ask! glass host))]
        (is (await! #(str/includes? (shown app) "y   Yes")))
        (glass/offer-recovery! glass true)
        (is (await! #(str/includes? (shown app) "Restart Parensail")))
        (Thread/sleep 350)
        (send! "y")
        (is (= :waiting (deref answer 200 :waiting)) "the hidden request takes no key")
        (glass/withdraw! glass :skip)
        (is (await! #(realized? answer)))
        (is (str/includes? (shown app) "Restart Parensail"))
        (send! "b")
        (is (= :release (deref recovered 3000 nil)))
        (is (await! #(not (str/includes? (shown app) "Restart Parensail"))))))))

(deftest inline-output-waits-while-a-request-is-open
  (with-screen {:inline? true}
    (fn [{:keys [glass send! sent] :as app}]
      (let [answer (asking app host)]
        (glass/print! glass "HTTP GET \"https://harmless.example\"")
        (is (not (str/includes? (sent) "harmless")))
        (is (str/includes? (shown app) "Run on host"))
        (send! "n")
        (is (false? (deref answer 3000 :timeout)))
        (is (await! #(str/includes? (sent) "harmless")))))))

(deftest a-line-is-drawn-with-unicode-and-not-with-letters-of-another-character-set
  (with-screen {}
    (fn [{:keys [ui sent]}]
      (screen/append! (:screen ui) :styled "────")
      (screen/draw! ui nil {})
      (is (await! #(str/includes? (sent) "────")))
      (is (not (re-find #"\033\(0|qqqq" (sent)))))))

(deftest the-tab-has-the-name-of-the-chat-without-control-characters-until-the-end
  (with-screen {}
    (fn [{:keys [glass sent]}]
      (dotimes [_ 2] (glass/status! glass {:title "Fix\033]52;c;eA==\007 界" :state "idle"}))
      (is (= ["Fix]52;c;eA== 界"] (map second (re-seq #"\033\]2;([^\033\007]*)\033\\" (sent)))))
      (glass/leave! glass)
      (is (< (str/index-of (sent) "\033[22;2t") (str/index-of (sent) "\033[23;2t")))
      (let [before (sent)]
        (glass/status! glass {:title "Late" :state "idle"})
        (is (= before (sent)))))))

(defn- reports [text]
  (for [[_ pairs] (re-seq #"\033\]7501;(state=[^\033]*)\033\\" text)]
    (update (into {} (map #(str/split % #"=" 2)) (str/split pairs #":"))
            "msg" #(when % (String. (.decode (Base64/getDecoder) ^String %) StandardCharsets/UTF_8)))))

(deftest the-tab-shows-what-the-chat-does-in-the-way-that-the-terminal-knows
  (with-screen {}
    (fn [{:keys [glass sent send!]}]
      (let [titles #(map second (re-seq #"\033\]2;([^\033]*)\033\\" (sent)))]
        (testing "a mark in the name"
          (doseq [state ["working" "blocked" "done" "error" "idle"]] (glass/status! glass {:title "Fix" :state state}))
          (is (= ["● Fix" "? Fix" "✓ Fix" "✗ Fix" "Fix"] (titles)))
          (is (empty? (reports (sent)))))
        (testing "a report, from the answer of the terminal on"
          (glass/status! glass {:title "Fix" :state "working"})
          (send! "\033]7501;?:states=idle,working,done,blocked,error:kinds=permission,question,auth\033\\")
          (glass/status! glass {:title "Fix" :state "blocked" :kind "permission" :text "Run on host:\n\033]2;x\007 界"})
          (is (= "Fix" (last (titles))))
          (is (= [{"state" "working" "app" "parensail" "msg" nil}
                  {"state" "blocked" "kind" "permission" "app" "parensail" "msg" "Run on host: ]2;x 界"}]
                 (reports (sent)))))
        (testing "a long text stays within the limit of the protocol"
          (glass/status! glass {:title "Fix" :state "done" :text (str/join (repeat 9000 "界"))})
          (is (<= 100 (alength (.getBytes ^String (get (last (reports (sent))) "msg") StandardCharsets/UTF_8)) 2048)))
        (testing "nothing stays behind"
          (glass/leave! glass)
          (is (= "clear" (get (last (reports (sent))) "state"))))))))

(deftest a-person-who-looks-elsewhere-is-called-once-when-the-chat-waits
  (with-screen {}
    (fn [{:keys [glass sent send!]}]
      (let [calls #(map second (re-seq #"\033\]9;([^\033]*)\033\\" (sent)))
            show! (fn [state text] (glass/status! glass {:title "Fix" :state state :text text}))]
        (show! "done" "Nobody has said that the person is away.")
        (send! "\033[O")
        (show! "working" nil)
        (dotimes [_ 2] (show! "blocked" "Run on host:\n\033]2;x\007 rm"))
        (show! "working" nil)
        (show! "done" "4;1;100")
        (send! "\033[I")
        (show! "working" nil)
        (show! "error" "The person sees this.")
        (is (= ["Needs you: Run on host: ]2;x rm" "Done: 4;1;100"] (calls)))
        (glass/leave! glass)
        (is (< (str/last-index-of (sent) "\033[?1004h") (str/last-index-of (sent) "\033[?1004l")))))))

(deftest the-colors-follow-a-terminal-that-changes-from-light-to-dark
  (with-screen {}
    (fn [{:keys [glass sent send!]}]
      (let [told (atom []) glass (assoc glass :color? true :on-colors #(swap! told conj %))
            answer! (fn [fg bg] (glass/typed! glass (str "\033]10;rgb:" fg "\007\033]11;rgb:" bg "\007")))
            asked #(count (re-seq #"\033\]11;\?" (sent)))]
        (answer! "0000/0000/0000" "ffff/ffff/ffff")
        (let [before (asked)]
          (glass/typed! glass "\033[?997;1n")
          (is (= (inc before) (asked)))
          (is (not (glass/recent-key? glass))))
        (answer! "ffff/ffff/ffff" "0000/0000/0000")
        (is (= [{:fg 0 :bg 0xffffff} {:fg 0xffffff :bg 0}] @told))
        (send! "x")
        (is (glass/recent-key? glass))))))

(deftest what-a-terminal-answers-is-not-a-key
  (with-screen {}
    (fn [{:keys [glass ui send!]}]
      (send! "\033]7501;?\033\\" "\033[O\033[I")
      (is (not (glass/recent-key? glass)))
      (let [line (future (terminal/prompt! ui))]
        (send! "a\033]7501;?\033\\\033[Ob\033[I\033]11;rgb:0000/0000/0000\007\r")
        (is (= "ab" (deref line 3000 :timeout)))))))

(deftest leaving-restores-the-terminal-and-nothing-paints-afterwards
  (with-screen {}
    (fn [{:keys [ui glass read! sent]}]
      (read! "one")
      (glass/leave! glass)
      (let [before (sent)]
        ;; Some terminal descriptions also restore the title.
        (is (re-find #"\033\[\?1049l(\033\[23;0;0t)?\z" before))
        (is (< (str/last-index-of before "\033[?1002h") (str/last-index-of before "\033[?1002l")))
        (is (= 1 (count (re-seq #"\033\[\?1007s\033\[\?1007l" before)) (count (re-seq #"\033\[\?1007h\033\[\?1007r" before))))
        (screen/append! (:screen ui) :styled "late output")
        (screen/draw! ui nil {})
        (glass/copy! glass "late copy")
        (is (= before (sent)))))))

(deftest only-a-paste-of-nothing-but-paths-and-one-key-ask-for-an-image
  (let [asked (atom []) sent (atom [])
        paste #(str "\033[200~" % "\033[201~")
        typed (fn [on-attach & texts]
                (reset! asked []) (reset! sent [])
                (with-screen {:on-attach on-attach}
                  (fn [{:keys [glass]}]
                    (doseq [text texts] (glass/typed! (assoc glass :on-input #(swap! sent conj %)) text))))
                (str/join @sent))
        attach #(swap! asked conj %)]
    (doseq [text ["Read this!\n\ny\n  indented \\path  " "" "\026\033y" "see /tmp/a.png" "/tmp/\033[200~x" "日本🔎"
                  (str "/" (.repeat "x" 9000))]]
      (testing (subs text 0 (min 20 (count text)))
        (is (= (str "a" (paste text) "b") (typed nil "a" (paste text) "b") (typed attach (str "a" (paste text) "b"))))
        (is (= (paste text) (typed attach "\033[200~" text "\033[201~")) "in more than one read")
        (doseq [n (range 1 6)]
          (is (= (str (paste text) "ok") (typed attach (str "\033[200~" text (subs "\033[201~" 0 n)) (subs "\033[201~" n) "ok"))
              "One read can end within the mark that ends a paste."))
        (is (empty? @asked))))
    (is (= "ab" (typed attach (str "a" (paste "/tmp/my\\ shot.png ") "b"))))
    (is (= [{:paths [["/tmp/my\\ shot.png"] ["/tmp/my shot.png"]] :text "/tmp/my\\ shot.png "}] @asked))
    (is (= "ab" (typed attach "a\026b")))
    (is (= [{:clipboard? true}] @asked))))

(deftest deleting-a-label-removes-the-image-from-the-draft
  (let [image {:image "one" :media-type "image/png" :width 40 :height 30}
        other (assoc image :image "two")
        sent (atom [])]
    (reset! client/attachments {"[Image 1]" image "[Image 2]" other})
    (try
      (with-redefs [client/call! (fn [_ prompt _] (swap! sent conj prompt)) link/settle! (constantly nil)]
        (with-screen {}
          (fn [{:keys [ui read! send!] :as app}]
            (let [submit (fn [& keys] (client/prompt! (apply read! keys)) (peek @sent))]
              (is (= {:content "Compare [Image 1] with [Image 2]" :images [image other]}
                     (submit "Compare \033[200~[Image 1]\033[201~ with [Image 2]")))
              (is (= {:content "Compare  [Image 2]" :images [other]}
                     (submit "Compare [Image 1]\177 [Image 2]")))
              (is (= "Compare [Image 1" (submit "Compare [Image 1]\033[D\033[3~")))
              (is (= "plain [Image 9" (submit "plain [Image 9]\177")))
              (terminal/echo! ui "Look at [Image 1]")
              (let [line (future (terminal/prompt! ui))]
                (is (await! #(str/includes? (shown app) "▣ [Image 1] PNG 40×30")))
                (send! "\r")
                (is (= "" (deref line 3000 :timeout))))))))
      (finally (reset! client/attachments {})))))

(deftest the-terminals-answer-about-its-colors-is-never-input-or-a-sign-of-the-person
  (with-screen {}
    (fn [{:keys [glass ui send!]}]
      (let [reported (promise)
            glass (assoc glass :color? true :on-colors #(deliver reported %))
            line (future (terminal/prompt! ui))]
        (is (nil? (glass/colors glass)))
        (glass/typed! glass "\033]10;rgb:abab/b2b2/bfbf\033\\\033]11;rgb:28/2c/34\007")
        (is (= {:fg 0xabb2bf :bg 0x282c34} (deref reported 1000 nil) (glass/colors glass)))
        (is (not (glass/recent-key? glass)))
        (glass/typed! glass "\033]11;rgb:zz/2c/34\007")
        (send! "\033[200~\033]11;rgb:00/00/00\007\033[201~kept\r")
        (is (str/ends-with? (deref line 3000 "timeout") "kept"))
        (is (= 0x282c34 (:bg (glass/colors glass))) "a paste cannot set colors")))))

(deftest trees-and-table-rules-keep-their-lines-on-the-terminal
  (with-screen {}
    (fn [{:keys [ui read!] :as app}]
      (screen/append! (:screen ui) :reply "```\n├── src\n│   └── a.clj\n```\n\n| a |\n|---|\n| 1 |\n\n> quoted")
      (read! "")
      (doseq [text ["├── src" "│   └── a.clj" "│ quoted"]]
        (is (str/includes? (shown app) text)))
      (is (re-find #"(?m)^  ─$" (shown app))))))

(deftest native-links-stay-balanced-when-a-path-changes
  (let [root (.getCanonicalFile (.toFile (java.nio.file.Files/createTempDirectory "links" (make-array java.nio.file.attribute.FileAttribute 0))))]
    (try
      (with-screen {}
        (fn [{:keys [glass term sent]}]
          (.setGraphemeClusterMode term true true)
          (let [glass (assoc glass :find-file (links/finder (constantly [(str root)])))
                render! (fn [name]
                          (let [before (count (sent))]
                            (glass/frame! glass {:rows [(str "see \033[36m" name "\033[0m now")] :cursor [0 0] :dock 0})
                            (subs (sent) before)))]
            (doseq [name ["abc #.clj" "def #.clj"]]
              (let [file (doto (io/file root name) (spit "x"))
                    text (render! name)]
                (is (str/includes? text (str "\033]8;;" (.toASCIIString (.toUri (.toPath file))) "\033\\")))
                (is (str/includes? text "\033]8;;\033\\"))))
            (let [script (doto (io/file root "script.clj") (spit "x"))]
              (is (.setExecutable script true))
              (is (not (str/includes? (render! (.getName script)) "\033]8;"))))
            (doseq [name ["run.command" "run.html" ".hidden.txt" "program.jar"]]
              (spit (io/file root name) "x")
              (is (not (str/includes? (render! name) "\033]8;")))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))
