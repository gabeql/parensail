(ns parensail.platform.macos
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.platform.program :as program])
  (:import [java.lang ProcessHandle]))

(defn- developer-directory
  "The directory of Xcode or of the Command Line Tools, or nil without either."
  []
  (let [{:keys [exit out]} (or (program/ask! {:seconds 10} "/usr/bin/xcode-select" "-p")
                               (throw (ex-info "xcode-select -p did not answer within 10 seconds. Try it in a shell." {})))]
    (when (zero? exit) (str/trim out))))

(defn- developer-tools
  "The platform's Git, Python, Swift and C compiler. Their /usr/bin stubs need a
  developer service unavailable to the sandbox."
  []
  (when-let [root (developer-directory)]
    (let [found (fn [& paths]
                  (some #(let [file (io/file root %)] (when (.exists file) (.getCanonicalPath file))) paths))
          ;; Xcode has a directory for each platform. The Command Line Tools have only one.
          toolchain (found "Toolchains/XcodeDefault.xctoolchain/usr" "usr")
          sdk (found "Platforms/MacOSX.platform/Developer/SDKs/MacOSX.sdk" "SDKs/MacOSX.sdk")]
      {:directories (distinct (keep found ["usr/bin" "Toolchains/XcodeDefault.xctoolchain/usr/bin"]))
       :readable (distinct (keep identity [(found "usr/bin/git")
                                           (found "Library/Frameworks/Python3.framework/Versions/Current")
                                           toolchain sdk
                                           ;; Xcode's Swift loads this library, and has its macros there.
                                           (found "../SharedFrameworks/llbuild.framework")
                                           (found "Platforms/MacOSX.platform/Developer/usr")]))
       :env (when sdk {"SDKROOT" sdk})})))

(def ^:private rules (slurp (io/resource "parensail/platform/macos/sandbox.sb")))
(def ^:private protection (slurp (io/resource "parensail/platform/macos/protect.sb")))

(defn- numbered [prefix values]
  (map-indexed (fn [i value] [(str prefix i) value]) values))

(defn- allow [access kind name]
  (format "\n(allow %s (%s (param \"%s\")))" access kind name))

(def ^:private own-group
  "Makes a program the first of a process group, and then becomes it. A process that
  loses its parent stays in the group, where it can be found. A second process looks
  each second whether the program still runs, and then ends the group, also when
  Parensail was killed. It is no child of the program, which knows its children, and
  keeps none of its streams open. macOS has no command for this, and Perl is a part of
  the system."
  ["/usr/bin/perl" "-e" (slurp (io/resource "parensail/platform/macos/group.pl"))])

(defn- confined [{:keys [root read-only? scratch write replace read executables jdk protected protect-git? pipe project-runtime? argv]}]
  (let [reads (numbered "READ" read)
        programs (numbered "PROGRAM" executables)
        writes (numbered "WRITE" (concat write (mapcat (fn [file] [file (str file ".lock") (str file ".new")]) replace)))
        denials (numbered "GIT" protected)
        profile (str rules
                     (str/join (for [[name path] reads]
                                 (allow "file-read*" (if (.isDirectory (io/file path)) "subpath" "literal") name)))
                     (str/join (for [[name] programs] (allow "file-read*" "literal" name)))
                     ;; Node loads its linked OpenSSL version's public config at startup.
                     ;; Permit that file, not Homebrew's etc/ directory or adjacent keys.
                     (when project-runtime? "\n(allow file-read* (regex #\"^/opt/homebrew/etc/openssl(@[0-9.]+)?/openssl\\.cnf$\"))")
                     (when scratch (allow "file-read* file-write*" "subpath" "SCRATCH"))
                     (str/join (for [[name] writes] (allow "file-read* file-write*" "subpath" name)))
                     (when pipe (allow "file-write-data" "literal" "PIPE"))
                     (when protect-git? protection)
                     (str/join (for [[name] denials] (format "\n(deny file-write* (subpath (param \"%s\")))" name))))
        parameters (concat [["WORKSPACE" root] ["JDK" jdk] ["ACCESS" (if read-only? "read" "write")]]
                           (when scratch [["SCRATCH" scratch]])
                           (when pipe [["PIPE" pipe]])
                           reads programs writes denials)]
    (concat own-group ["/usr/bin/sandbox-exec"]
            (mapcat (fn [[name value]] ["-D" (str name "=" value)]) parameters)
            ["-p" profile "--"] argv)))

(def ^:private clipboard-script (slurp (io/resource "parensail/platform/macos/clipboard.js")))

(defn- placeholder?
  "macOS has a file for each developer tool. Without the tools, it opens a window."
  [path]
  (and (str/starts-with? path "/usr/bin/") (nil? (developer-tools))))

(defn- java-home []
  (let [{:keys [exit out]} (program/ask! {:seconds 10} "/usr/libexec/java_home")]
    (when (= 0 exit) (str/trim out))))

(def functions
  {:check! (constantly nil)
   :placeholder? placeholder?
   :java-home java-home
   :confined confined
   :program (fn [^Process proc] (.toHandle proc))
   :end-group (fn [id] ["/bin/sh" "-c" "kill -KILL -- \"-$1\"" "sh" (str id)])
   :inner-id (fn [^ProcessHandle child] (.pid child))
   ;; All programs share one loopback network, so a port would be open to each of them.
   :own-ports? false
   ;; macOS notes the time once, when the process starts.
   :started (fn [pid] (-> (ProcessHandle/of pid) (.flatMap #(.startInstant (.info ^ProcessHandle %))) (.map str) (.orElse nil)))
   :developer-tools developer-tools
   ;; What the user installed comes first, as in a shell. The developer tools must
   ;; precede their stubs in /usr/bin.
   :program-directories (fn [developer]
                          (concat ["/opt/homebrew/bin" "/usr/local/bin"] developer
                                  ["/usr/bin" "/bin" "/usr/sbin" "/sbin"]))
   :language-server-directories ["/opt/homebrew/bin" "/usr/local/bin" "/usr/bin"]
   :terminal {:request 0x20007471 :signals-stop? true}
   :locale "en_US.UTF-8"
   :shared-parent? #{"/Volumes"}
   :clipboard-image (fn [file] {:argv ["/usr/bin/osascript" "-l" "JavaScript" "-e" clipboard-script file]})
   :open-url (fn [url] ["/usr/bin/open" url])})
