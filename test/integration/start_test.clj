(ns integration.start-test
  "The start of the terminal application as a person sees it: real processes, a virtual
  terminal and a local model."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [parensail.image :as image]
            [parensail.image.store :as store]
            [parensail.security.sandbox :as sandbox]
            [parensail.server :as server]
            [parensail.ui.glass :as glass]
            [support.http :as http])
  (:import [com.sun.net.httpserver HttpExchange]
           [java.io ByteArrayOutputStream]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent LinkedBlockingQueue TimeUnit]
           [org.jline.terminal Size]
           [org.jline.terminal.impl LineDisciplineTerminal]))

(defn- answer [text]
  (http/sse {:choices [{:delta {:content text} :finish_reason "stop"}]} "[DONE]"))

(defn- model
  "Gives these answers to prompts. The terminal also asks for the list of models."
  [answers]
  (let [left (atom answers)]
    (repeat (fn [^HttpExchange exchange]
              ((if (= "GET" (.getRequestMethod exchange))
                 (http/respond 200 {} "{\"data\":[]}")
                 (ffirst (swap-vals! left rest)))
               exchange)))))

(defn- plain [text] (str/replace (str text) #"\033\[[0-9;]*m" ""))

(defn- change
  "A live change as an earlier session saved it."
  [name source]
  {:name name :source source :base (#'image/base name)})

(def ^:private marked
  "The status below the draft then names the model as MARKED m."
  (change "parensail.ui.ribbon/safe" "(defn- safe [s] (if (= \"m\" s) \"MARKED m\" (str s)))"))

(defn- with-app
  "Runs the application, with :changes that are saved. Calls opened! with a function that types, as soon as there is a
  terminal. Then calls f with that function, one that waits until the screen has a text,
  and the future of the application."
  [{:keys [changes] :as settings} answers opened! f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "start" (make-array FileAttribute 0))))
        workspace (doto (io/file root "work") .mkdir)
        settings (merge {:workspace (str workspace) :state-dir (io/file root "state") :guidance-dir (io/file root "none")
                         :model "m" :save? true :interactive? true}
                        (dissoc settings :changes))
        _ (when changes (store/save! {:state-dir (io/file root "state")} nil changes nil))
        screens (LinkedBlockingQueue.)
        ;; A change of the screen is an event, so nothing here has to look again and again.
        shows! (fn [& texts]
                 ;; One limit for all screens together, because a clock on the screen changes it each second.
                 (loop [seen [] end (+ (System/nanoTime) (.toNanos TimeUnit/SECONDS 60))]
                   (let [{:keys [frame starting] :as screen} (.poll screens (- end (System/nanoTime)) TimeUnit/NANOSECONDS)
                         shown (plain (str/join "\n" (cons starting (:rows frame))))]
                     (when-not screen
                       (throw (ex-info (str "The screen never showed " (pr-str texts) ". It shows:\n" (peek seen)) {})))
                     (if (every? #(str/includes? shown %) texts) (conj seen shown) (recur (conj seen shown) end)))))]
    (try
      (http/with-provider :openai-chat (model answers)
        (fn [connection _]
          (with-open [term (LineDisciplineTerminal. "test" "xterm-256color" (ByteArrayOutputStream.) StandardCharsets/UTF_8)]
            (.setSize term (Size. 100 30))
            (let [current (promise)
                  type! #(glass/typed! @current %)
                  connect (fn [options]
                            (let [opened (assoc (glass/open term options) :close! (constantly nil))]
                              (add-watch (:state opened) ::screen (fn [_ _ _ now] (.put screens (select-keys now [:frame :starting]))))
                              (deliver current opened)
                              opened))
                  start! glass/start!]
              (with-redefs [glass/connect connect
                            glass/start! (fn [& args] (apply start! args) (opened! type!))]
                (let [running (future (server/run (assoc settings :connection connection)))]
                  (f type! shows! running)))))))
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(deftest what-is-typed-before-the-interface-opens-is-not-lost
  (with-app {} [(answer "Early answer.")] (fn [type!] (type! "Earl") (type! "y question\r"))
    (fn [type! shows! running]
      (let [seen (shows! "Early answer.")]
        (is (some #(str/includes? % "Starting… program loaded") seen))
        (is (some #(str/includes? % "Early question") seen))
        (is (not (str/includes? (peek seen) "Starting…"))))
      (type! "(exit)\r")
      (is (str/includes? (str @running) "parensail resume")))))

(deftest a-person-can-leave-while-the-live-process-does-not-start
  (let [process (promise)]
    (with-redefs [sandbox/launch-image (fn []
                                         (let [silent (.start (ProcessBuilder. ["sleep" "600"]))]
                                           (deliver process silent)
                                           silent))]
      (with-app {} [] (fn [_])
        (fn [type! shows! running]
          (shows! "Starting…")
          @process
          (type! "\003")
          (is (nil? @running))
          (is (not (.isAlive ^Process @process))))))))

(deftest saved-changes-take-over-from-the-release-and-the-draft-stays
  (with-app {:changes [marked]} [] (fn [type!] (type! "half a thought"))
    (fn [type! shows! running]
      (let [seen (shows! "half a thought" "MARKED m")]
        (is (some #(and (str/includes? % "half a thought") (not (str/includes? % "MARKED"))) seen)))
      (type! " more")
      (shows! "half a thought more" "MARKED m")
      (type! "\003")
      (shows! "Ask anything")
      (type! "(exit)\r")
      @running)))

(deftest a-command-that-replaces-the-interface-is-not-typed-again
  (with-app {:changes [marked]} [] (fn [_])
    (fn [type! shows! running]
      (shows! "Ask anything" "MARKED m")
      (type! "(live :reset)\r")
      (shows! "Running the release without live changes.")
      (type! "(help \"modle\")\r")
      (shows! "There is no page and no function \"modle\".")
      (type! "(exit)\r")
      @running)))

(deftest saved-changes-wait-for-the-end-of-a-turn
  (let [slow (fn [exchange] (Thread/sleep 4000) ((answer "Slow answer.") exchange))]
    (with-app {:changes [marked]} [slow] (fn [type!] (type! "Question\r"))
      (fn [type! shows! running]
        (is (not-any? #(str/includes? % "MARKED") (shows! "Slow answer.")))
        ;; The new interface shows the same chat.
        (shows! "Question" "Slow answer." "MARKED m")
        (type! "(exit)\r")
        @running))))

(deftest saved-changes-that-fail-leave-the-release-with-a-note
  (with-app {:changes [(change "parensail.ui.ribbon/safe" "(def safe (throw (ex-info \"Broken\" {})))")]}
    [(answer "Still here.")] (fn [_])
    (fn [type! shows! running]
      (shows! "safe: Broken" "(live :undo) brings them back")
      (type! "Are you there?\r")
      (shows! "Still here.")
      (type! "(exit)\r")
      @running)))

(deftest control-forms-and-shell-lines-run-without-reaching-the-model
  ;; A line that reached the model would take the answer to the next one away.
  (with-app {} [(answer "The only answer.") (answer "Notes.")] (fn [_])
    (fn [type! shows! running]
      (shows! "Ask anything")
      (type! "(help \"modle\")\r")
      (shows! "There is no page and no function \"modle\".")
      (type! "(trace :full)\r")
      (shows! "Trace: full")
      (type! "(shell \"echo from the $((40 + 2))nd shell; exit 3\")\r")
      (shows! "from the 42nd shell" "exit 3")
      (type! "(shell \"echo beg$((40 + 2))un; sleep 600\")\r")
      (shows! "beg42un")
      (type! "\033")
      (shows! "Stopped.")
      (type! "/usr/bin/env is what?\r")
      (shows! "The only answer.")
      (type! "(compact \"Keep the path.\")\r")
      (shows! "are now a summary")
      (type! "(exit)\r")
      @running)))
