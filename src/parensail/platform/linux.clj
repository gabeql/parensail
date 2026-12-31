(ns parensail.platform.linux
  "Bubblewrap gives a program its own file tree, processes and network. AppArmor
  protects names in it, and seccomp blocks what a file tree cannot hide."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [parensail.platform.program :as program])
  (:import [java.io File]
           [java.lang ProcessHandle]
           [java.nio ByteBuffer ByteOrder]
           [java.nio.file Files NoSuchFileException Path]))

;; System calls

(def ^:private calls
  "The numbers of the kernel's headers: AUDIT_ARCH_* and __NR_*."
  {"amd64" {:architecture 0xC000003E :socket 41 :forbidden {:add_key 248 :request_key 249 :keyctl 250 :io_uring_setup 425}}
   "aarch64" {:architecture 0xC00000B7 :socket 198 :forbidden {:add_key 217 :request_key 218 :keyctl 219 :io_uring_setup 425}}})

(def ^:private allow 0x7FFF0000)
(def ^:private refuse "EPERM" 0x00050001)
(def ^:private end-process 0x80000000)

(defn- filter-program
  "A seccomp filter as [operation if-true if-false value] rows, in the kernel's
  classic BPF. A jump counts the rows to skip. The keyring of the user is outside
  every namespace. A Unix socket reaches any program whose socket file is
  readable, and a VM socket (40) reaches the machine's host. Socket pairs stay."
  [{:keys [architecture socket forbidden]}]
  (let [load-word 0x20 equal 0x15 at-least 0x35 return 0x06
        unless (fn [test value result] [[test 0 1 value] [return 0 0 result]])]
    (concat
     [[load-word 0 0 4] [equal 1 0 architecture] [return 0 0 end-process]
      [load-word 0 0 0]]
     ;; The x32 variant of each call has another number.
     (unless at-least 0x40000000 refuse)
     (mapcat #(unless equal % refuse) (vals forbidden))
     [[equal 1 0 socket] [return 0 0 allow]
      ;; The address family is the first argument.
      [load-word 0 0 16]]
     (unless equal 1 refuse)
     (unless equal 40 refuse)
     [[return 0 0 allow]])))

(defn- filter-bytes [rows]
  (let [buffer (.order (ByteBuffer/allocate (* 8 (count rows))) ByteOrder/LITTLE_ENDIAN)]
    (doseq [[operation if-true if-false value] rows]
      (doto buffer
        (.putShort (short operation)) (.put (byte if-true)) (.put (byte if-false)) (.putInt (unchecked-int value))))
    (.array buffer)))

(def ^:private filter-content
  (delay (filter-bytes (filter-program (or (calls (System/getProperty "os.arch"))
                                           (throw (ex-info "Parensail runs only on x86-64 and ARM64 processors on Linux." {})))))))

(defonce ^:private filter-file (atom nil))

(defn- filter-path
  "A file with the filter. The system can delete it while this process runs."
  []
  (locking filter-file
    (when-not (some-> ^File @filter-file .exists)
      (let [file (doto (File/createTempFile "parensail-filter" nil) .deleteOnExit)]
        (io/copy @filter-content file)
        (reset! filter-file file)))
    (str @filter-file)))

;; File tree

(defn- path-of ^Path [path] (Path/of path (make-array String 0)))
(defn- below? [path directory] (.startsWith (path-of path) ^String directory))
(defn- depth [path] (.getNameCount (path-of path)))
(defn- exists? [path] (.exists (io/file path)))

(defn- system-files
  "Installed programs, with the public settings that they read at their start."
  []
  (concat ["--ro-bind" "/usr" "/usr"]
          (mapcat (fn [path]
                    (let [file (.toPath (io/file path))]
                      (cond (Files/isSymbolicLink file) ["--symlink" (str (Files/readSymbolicLink file)) path]
                            (exists? path) ["--ro-bind" path path])))
                  ["/bin" "/sbin" "/lib" "/lib32" "/lib64" "/libx32"])
          (mapcat (fn [path] ["--ro-bind" path path])
                  (filter exists?
                          (concat ["/etc/alternatives" "/etc/group" "/etc/ld.so.cache" "/etc/localtime" "/etc/nsswitch.conf"
                                   "/etc/passwd" "/etc/ssl/certs" "/etc/ssl/openssl.cnf" "/etc/timezone"]
                                  ;; Debian keeps the settings of a JDK outside its directory.
                                  (for [^String name (.list (io/file "/etc")) :when (re-matches #"java-\d+-openjdk" name)]
                                    (str "/etc/" name)))))))

(defn- mount [access path] [(if (= :write access) "--bind" "--ro-bind") path path])

(defn- real?
  "Whether a path exists and has no link in it. Bubblewrap follows links on the
  host, and a program in another sandbox can replace a directory with one."
  [path]
  (let [file (io/file path)] (and (.exists file) (= path (.getCanonicalPath file)))))

(defn- shared-directory
  "Shows only the grants in a directory where a program can also replace files. A
  mounted file cannot be replaced, and one that does not exist cannot be mounted.
  So those files are links to a second mount of the whole directory, in which the
  AppArmor profile refuses everything else."
  [index grants replace dir]
  (let [second (str "/parensail-shared/" index)
        inside #(= dir (.getParent (io/file %)))
        files (filter inside replace)]
    (concat ["--tmpfs" dir]
            (mapcat (fn [[path access]] (mount access path))
                    (sort-by (comp depth key) (filter (fn [[path]] (and (below? path dir) (real? path) (not (some #{path} files)))) grants)))
            (mapcat (fn [file] ["--symlink" (str second "/" (.getName (io/file file))) file]) files)
            ["--remount-ro" dir "--bind" dir second])))

(defn- protect
  "Mounts a directory in a writable one again as read-only. Nothing in the sandbox
  can move such a mount, but it could move a directory around it and put a link
  there for the next start. So this takes the outermost directory."
  [writable path]
  (when-let [tree (first (filter #(below? path %) writable))]
    (let [outermost (str (.resolve (path-of tree)
                                   (.getName (.relativize (path-of tree) (path-of path)) 0)))]
      (when-not (real? outermost)
        (throw (ex-info (str "The .git file of the workspace names a directory that does not exist: " path) {})))
      (mount :read outermost))))

(defn- file-tree [{:keys [root read-only? scratch write replace read executables jdk protected]}]
  (let [writable (cond-> write scratch (conj scratch) (not read-only?) (conj root))
        in-writable? (fn [path] (some #(below? path %) writable))
        shared (filter real? (remove in-writable? (distinct (map #(.getParent (io/file %)) replace))))
        grants (merge (zipmap (concat read (filter #(.isFile (io/file %)) executables) [jdk root]) (repeat :read))
                      (zipmap writable (repeat :write)))]
    (concat (mapcat (fn [[path access]] (mount access path))
                    (sort-by (comp depth key)
                             (filter (fn [[path access]]
                                       (and (real? path) (or (= :write access) (not (in-writable? path)))
                                            (not-any? #(below? path %) shared)))
                                     grants)))
            (apply concat (map-indexed #(shared-directory %1 grants replace %2) shared))
            (mapcat #(protect writable %) protected))))

;; Launch

(def ^:private profile "The name in the AppArmor file, with the number of its rules." "parensail-2")

(defn- command [profile arguments argv]
  ;; Java cannot give a child an open file, and Bubblewrap reads its filter from one.
  ;; The shell stays. When the program ends, Bubblewrap would wait for all that the
  ;; program left behind. So it has to end with its parent, which must not be Java:
  ;; there each thread counts as a parent of its own.
  (concat ["/bin/sh" "-c" "exec 3< \"$0\" && { \"$@\" 3<&3; exit $?; }" (filter-path)
           "/usr/bin/aa-exec" "-p" profile "--"
           "/usr/bin/bwrap" "--unshare-all" "--unshare-user" "--disable-userns" "--cap-drop" "ALL" "--new-session" "--die-with-parent" "--seccomp" "3"]
          (system-files) arguments
          ;; These come last, so that no path in them can come from the host.
          ["--proc" "/proc" "--dev" "/dev" "--remount-ro" "/" "--"] argv))

(defonce ^:private ready? (atom false))

(defn- defect
  "Why the sandbox does not work here, or nil."
  []
  (try
    (let [{:keys [exit out]} (apply program/ask! {:seconds 20 :errors? true}
                                    (command profile [] ["/bin/sh" "-c" "! mkdir /dev/.git 2> /dev/null"]))]
      (cond (nil? exit) "Bubblewrap did not answer within 20 seconds."
            (not (zero? exit)) (or (not-empty (str/trim out)) "The AppArmor profile is not enforced.")))
    (catch java.io.IOException e (ex-message e))))

(defn- remedy
  "What check.sh says, which is the command that prepares this computer. A checkout
  and an installation have the file, because the command copies another one beside it."
  []
  (let [here (System/getProperty "user.dir")
        script (some #(let [file (io/file here % "linux" "check.sh")] (when (.isFile file) file))
                     ["platform" "src/parensail/platform"])]
    (some-> (program/ask! {:seconds 20 :errors? true} "/bin/sh" (str script)) :out str/trim not-empty)))

(defn- check!
  "Refuses to run anything with a part of the sandbox missing."
  []
  (when-not @ready?
    (let [problem (defect)]
      (when problem
        (throw (ex-info (str "The sandbox cannot start. " (or (remedy) problem)) {})))
      (reset! ready? true))))

(defn- confined [{:keys [protect-git? cwd argv] :as limits}]
  (check!)
  (command (if protect-git? profile (str profile "-cleanup")) (concat (file-tree limits) ["--chdir" cwd]) argv))

(defn- program
  "The shell starts Bubblewrap, that the first process of the new namespace, and that
  one the program."
  [^Process proc]
  (let [child (fn [^ProcessHandle handle]
                (with-open [children (.children handle)] (.orElse (.findFirst children) nil)))]
    (some-> (.toHandle proc) child child child)))

(defn- inner-id
  "The last of the process numbers in each namespace, or nil after its end."
  [^ProcessHandle child]
  (try (some->> (slurp (str "/proc/" (.pid child) "/status")) (re-find #"(?m)^NSpid:.*\s(\d+)$") second parse-long)
       (catch java.io.IOException _ nil)))

(defn- started
  "The boot of the computer and the ticks from there to the start of the process. Java
  gives a time of day, which changes when somebody sets the clock."
  [pid]
  (try (let [;; Not slurp, which asks how much there is, and this file refuses that.
             stat (Files/readString (Path/of (str "/proc/" pid "/stat") (make-array String 0)))
             ;; The name of the program stands in parentheses and can have any character.
             fields (str/split (subs stat (+ 2 (str/last-index-of stat ")"))) #" ")]
         (str (str/trim (slurp "/proc/sys/kernel/random/boot_id")) "/" (nth fields 19)))
       (catch NoSuchFileException _ nil)))

(def ^:private clipboard-script (slurp (io/resource "parensail/platform/linux/clipboard.sh")))

(def functions
  {:check! check!
   :placeholder? (constantly false)
   :java-home (constantly nil)
   :confined confined
   :program program
   :inner-id inner-id
   :own-ports? true
   :started started
   :developer-tools (constantly nil)
   :program-directories (constantly ["/usr/local/bin" "/usr/bin" "/bin" "/usr/sbin" "/sbin"])
   :language-server-directories ["/usr/local/bin" "/usr/bin"]
   :terminal {:request 0x5422}
   :locale "C.UTF-8"
   :shared-parent? (fn [path] (boolean (re-matches #"/home|/mnt|(?:/run)?/media(?:/[^/]+)?" path)))
   :clipboard-image (fn [file] {:argv ["/bin/sh" "-c" clipboard-script "sh" file]
                                :env ["PATH" "WAYLAND_DISPLAY" "DISPLAY" "XDG_RUNTIME_DIR" "XAUTHORITY"]})
   :open-url (fn [url] ["/usr/bin/xdg-open" url])})
