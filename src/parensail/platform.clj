(ns parensail.platform
  "What depends on the operating system. Each system has one namespace with the
  same functions. The rest of the application calls only this one."
  (:require [parensail.platform.linux :as linux]
            [parensail.platform.macos :as macos]
            [parensail.platform.terminal :as terminal])
  (:import [java.lang ProcessHandle]))

(def ^:private system
  (if (= "Linux" (System/getProperty "os.name")) linux/functions macos/functions))

(defn confined
  "The command line that runs :argv under these limits. Paths are canonical.
  :root             the workspace, readable, and writable unless :read-only?
  :cwd              the directory to start in
  :scratch          a writable directory, or nil
  :write            more writable directories
  :replace          files that a program can create and replace as Git does, through
                    NAME.lock and NAME.new beside them
  :read             readable directories, with all that is in them, and files
  :executables      readable files. A directory among them is not readable
  :jdk              the Java installation, readable
  :protected        existing directories in a writable one that must not change. A system
                    can protect the outermost directory around one instead, because a
                    program could move that and put a link in its place
  :protect-git?     no Git configuration, hook or new .git can be written anywhere
  :pipe             a named pipe in a readable directory that can be written to, or nil.
                    Linux cannot tell pipes apart, so there a program can write to each
                    one in a readable directory. That needs a pipe that the person made
                    in a directory that they allowed
  :project-runtime? whether installed runtimes need their public configuration, which on
                    Linux is always readable
  There is no network and no socket of another program. Installed programs and the
  public settings of the system are readable. Any other file cannot be read. Its name
  can be visible or not."
  [limits]
  ((:confined system) limits))

(defn own-ports?
  "Whether a confined program can open a port that only itself and its children reach."
  []
  (:own-ports? system))

(defn check!
  "Throws an error that says what to do if the sandbox cannot work on this computer."
  []
  ((:check! system)))

(defn placeholder?
  "Whether a program is only a stand-in that offers to install the real one."
  [path]
  ((:placeholder? system) (str path)))

(defn java-home
  "The Java installation that the system names, or nil."
  []
  ((:java-home system)))

(defn program
  "The process that :argv of confined became, also when the system starts others
  around it. nil while it starts."
  ^ProcessHandle [^Process proc]
  ((:program system) proc))

(defn inner-id
  "The ID that a confined program sees for a process that it started."
  [^ProcessHandle child]
  ((:inner-id system) child))

(defn end-group
  "The command that ends all that a confined program left behind, or nil if the sandbox
  does that itself. id is the number of its process, which can have ended."
  [id]
  (when-let [command (:end-group system)] (command id)))

(defn started
  "A text that tells a process from a later one with the same number, or nil if none
  runs with it."
  [pid]
  ((:started system) pid))

(defn developer-tools
  "Git and other tools that are not in a directory for installed programs:
  :directories for the search path, :readable paths, and variables in :env."
  []
  ((:developer-tools system)))

(defn program-directories
  "Where installed programs are, in the order of a search path. developer has the
  directories of the developer tools."
  [developer]
  ((:program-directories system) developer))

(defn language-server-directories
  "Where a language server can be when the search path does not name it. The
  person's own installations come first."
  []
  (:language-server-directories system))

(defn leave-terminal!
  "Makes the system refuse the terminal of the person to every program that this
  process starts from now on. Calling it again changes nothing."
  []
  (terminal/leave! (:terminal system)))

(defn locale
  "A UTF-8 locale that each installation has."
  []
  (:locale system))

(defn shared-parent?
  "Whether each entry of this directory is a tree of its own, such as a disk."
  [path]
  ((:shared-parent? system) (str path)))

(defn clipboard-image
  "A command that writes the image on the clipboard to a file as PNG: :argv, and
  :env with the names of the variables that it needs. Without a file, its output
  can say why."
  [file]
  ((:clipboard-image system) (str file)))

(defn open-url
  "The command that shows a web address in the person's browser."
  [url]
  ((:open-url system) url))
