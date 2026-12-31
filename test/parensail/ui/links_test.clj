(ns parensail.ui.links-test
  (:require [clojure.java.io :as io]
            [clojure.test :refer [deftest is]]
            [parensail.ui.links :as links])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [org.jline.utils AttributedString]))

(defn- with-files [f]
  (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "links" (make-array FileAttribute 0))))
        project (doto (io/file root "project") .mkdir)]
    (try
      (doseq [name ["src.clj" "Me at the zoo [1].webm" "x.pdf/inside"]]
        (doto (io/file project name) io/make-parents (spit "text")))
      (spit (io/file root "outside.txt") "text")
      (Files/createSymbolicLink (.toPath (io/file project "leads-out.txt")) (.toPath (io/file root "outside.txt")) (make-array FileAttribute 0))
      (f project)
      (finally (run! io/delete-file (reverse (file-seq root)))))))

(defn- linked [project rows]
  (let [rows (mapv #(AttributedString/fromAnsi ^String % (int 4)) rows)]
    (mapv (fn [row found] (mapv (fn [{:keys [from to uri]}] [(subs (str row) from to) (.getName (io/file (java.net.URI/create uri)))]) found))
          rows (links/find-all (links/finder (constantly [(str project)])) rows))))

(deftest a-name-is-a-link-only-if-it-is-a-file-of-the-chat
  (with-files
    (fn [project]
      (is (= [[["src.clj:12" "src.clj"]] [] [] [] []]
             (linked project ["(src.clj:12), missing.clj" "../outside.txt" "leads-out.txt" "x.pdf" "https://example.org/src.clj"]))))))

(deftest a-name-with-spaces-is-a-link-also-when-it-goes-on-in-the-next-row
  (with-files
    (fn [project]
      (is (= [[["Me at the zoo [1].webm" "Me at the zoo [1].webm"]]]
             (linked project ["saved as \033[36mMe at the zoo [1].webm\033[0m."])))
      (is (= [[["Me at the" "Me at the zoo [1].webm"]] [["zoo [1].webm" "Me at the zoo [1].webm"]]]
             (linked project ["  as \033[36mMe at the\033[0m" "  \033[36mzoo [1].webm\033[0m."]))))))

(deftest scripts-and-unknown-types-are-plain-text
  (with-files
    (fn [project]
      (doseq [name ["run.command" "page.html" "picture.svg" "tool.jar"]]
        (spit (io/file project name) "x")
        (is (= [[]] (linked project [name])))))))
