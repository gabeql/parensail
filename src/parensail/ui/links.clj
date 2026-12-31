(ns parensail.ui.links
  "Resolve paths in the displayed text. Only the core can turn a path into a link."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.io File]
           [org.jline.utils AttributedString AttributedStringBuilder AttributedStyle]))

(def ^:private keep-nanos "How long a look at the disk counts. Rows are drawn many times a second." 3000000000)

(defn- below? [^File file dirs]
  (some #(.startsWith (.toPath file) (.toPath (io/file %))) dirs))

(defn- target [^File file]
  ;; The terminal chooses the application. Don't link scripts or executable files.
  (when (and (not (re-find #"/\." (str file)))
             (re-find #"(?i)\.(?:clj[cs]?|edn|md|txt|json|toml|ya?ml|css|rs|go|c|cc|cpp|h|hpp|java|kt|swift|png|jpe?g|gif|webp|heic|bmp|tiff?|pdf|mp3|wav|m4a|flac|ogg|mp4|mov|webm|mkv)$" (.getName file))
             (not (.canExecute file)))
    (.toASCIIString (.toUri (.toPath file)))))

(defn finder
  "Returns a function that resolves text such as src/a.clj:12 to a link target or nil.
  dirs returns the directories of the chat. The first one is where a relative
  path starts. Nothing outside the workspace directories is looked up, because
  even a look can make a system mount a share."
  [dirs]
  (let [known (atom {})
        home (System/getProperty "user.home")
        look (fn [text]
               (let [dirs (dirs)
                     path (-> text (str/replace #":\d+(?:[:-]\d+)?$" "") (str/replace #"^~(?=/)" (str/re-quote-replacement home)))
                     within? #(when (and (below? % dirs) (.isFile ^File %)) %)
                     file (.toFile (.normalize (.toPath (if (str/starts-with? path "/") (io/file path) (io/file (str (first dirs)) path)))))]
                 ;; A link can lead elsewhere, and its name can hide what it is.
                 (some-> (within? file) .getCanonicalFile within? target)))]
    (fn [text]
      (when (and (< 2 (count text) 1000) (re-find #"[./]" text) (not (re-find #"\p{Cntrl}|://" text)))
        (let [now (System/nanoTime)
              [until file :as hit] (@known text)]
          (if (and hit (< now until))
            file
            (let [file (try (look text) (catch java.nio.file.InvalidPathException _ nil))]
              (swap! known #(assoc (if (< (count %) 2000) % {}) text [(+ now keep-nanos) file]))
              file)))))))

(defn- runs
  "The parts of a row in one style, such as code, without the spaces around them."
  [^AttributedString row]
  (loop [start 0 out []]
    (if (= start (.length row))
      out
      (let [end (.runLimit row start)
            text (subs (str row) start end)
            left (+ start (- (count text) (count (str/triml text))))]
        (recur end (cond-> out
                     (not (str/blank? text)) (conj {:from left :to (+ left (count (str/trim text))) :text (str/trim text)
                                                    :style (.styleAt row left)})))))))

(defn- words [{:keys [from text]}]
  (let [found (re-matcher #"[^\s\"'`()\[\]{}<>,;│┃]*[^\s\"'`()\[\]{}<>,;│┃.:]" text)]
    (loop [out []]
      (if (.find found)
        (recur (conj out {:from (+ from (.start found)) :to (+ from (.end found)) :text (.group found)}))
        out))))

(defn- broken
  "A name that starts at the end of one row and goes on in the next one."
  [find-file [above below]]
  (let [a (peek above) b (first below)]
    (when (and a b (= (:style a) (:style b)) (not= AttributedStyle/DEFAULT (:style a)))
      (some find-file [(str (:text a) (:text b)) (str (:text a) " " (:text b))]))))

(defn find-all
  "Resolve the links in each row to character ranges and native URIs."
  [find-file rows]
  (let [parts (mapv runs rows)
        over (mapv (partial broken find-file) (partition 2 1 [[]] parts))]
    (vec (for [i (range (count rows))
               :let [parts (parts i)
                     above (when (pos? i) (over (dec i)))]]
           (vec (for [[k part] (map-indexed vector parts)
                      link (let [hit (or (when (and above (zero? k)) above)
                                         (when (and (over i) (= k (dec (count parts)))) (over i))
                                         (find-file (:text part)))]
                             (if hit
                               [(assoc part :uri hit)]
                               (keep #(when-let [target (find-file (:text %))] (assoc % :uri target)) (words part))))]
                  (select-keys link [:from :to :uri])))))))

(defn mark
  "Add OSC 8 hyperlinks without changing the row's width or style."
  ^AttributedString [^AttributedString row links]
  (if (empty? links)
    row
    (let [out (AttributedStringBuilder.)]
      (loop [start 0 [{:keys [from to uri]} & more] links]
        (if from
          (do
            (.append out row (int start) (int from))
            (.append out (str "\033]8;;" uri "\033\\") AttributedStyle/HIDDEN)
            (.append out row (int from) (int to))
            (.append out "\033]8;;\033\\" AttributedStyle/HIDDEN)
            (recur to more))
          (.toAttributedString (.append out row (int start) (.length row))))))))
