;; Hold a window back until the user is looking at the Claude pane.
;;
;;   ,wait-for-focus [--title T] [--body B]            block until the pane is in front
;;   ,wait-for-focus [--title T] [--body B] -- CMD...  then run CMD, exiting with its status
;;
;; When the user is elsewhere, it posts a toast with T and B; clicking it jumps
;; to the pane (via terminal-notifier, else a plain wezterm toast). Outside wezterm it does not wait.

(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[cheshire.core :as json]
         '[clojure.string :as str])

(defn- wezterm-cli
  "The CLI bundled with the running GUI; a wezterm of another version fails to decode its replies."
  []
  (if-let [dir (System/getenv "WEZTERM_EXECUTABLE_DIR")]
    (str (fs/path dir "wezterm"))
    "wezterm"))

(defn- wezterm-json [& args]
  (let [r (apply p/shell {:out :string :err :string :continue true}
                 (wezterm-cli) "cli" (concat args ["--format" "json"]))]
    (when (zero? (:exit r)) (json/parse-string (:out r) true))))

(defn- wezterm-frontmost?
  "Whether wezterm is the frontmost app; true where lsappinfo (macOS) is missing."
  []
  (if-not (fs/which "lsappinfo")
    true
    (let [front (:out (p/shell {:out :string :continue true} "lsappinfo" "front"))
          info (:out (p/shell {:out :string :continue true}
                              "lsappinfo" "info" "-only" "bundleid" (str/trim front)))]
      (str/includes? (str info) "com.github.wez.wezterm"))))

(defn- looking-at-pane? [pane]
  (and (wezterm-frontmost?)
       (some #(= pane (str (:focused_pane_id %))) (wezterm-json "list-clients"))))

(def ^:private terminal-notifier-app "/opt/homebrew/opt/terminal-notifier/terminal-notifier.app")

(defn terminal-notifier-args
  "Arguments for a toast whose click brings wezterm forward on `pane`; -group makes a repeat replace it."
  [pane title body]
  ["-title" title "-message" body
   "-group" (str "wait-for-focus-" pane)
   "-activate" "com.github.wez.wezterm"
   "-execute" (str (wezterm-cli) " cli activate-pane --pane-id " pane)])

(defn- notify-clickable!
  "Launched through `open` so LaunchServices starts it outside Claude's sandbox, where it may post; -n keeps a running instance from swallowing the args."
  [pane title body]
  (apply p/shell "open" "-n" "-a" terminal-notifier-app "--args"
         (terminal-notifier-args pane title body)))

(defn- notify-osc!
  "Posts a wezterm toast by writing OSC 777 to the pane's tty."
  [pane title body]
  (when-let [tty (some #(when (= pane (str (:pane_id %))) (:tty_name %))
                       (wezterm-json "list"))]
    (spit tty (str "\u001b]777;notify;" title ";" body "\u001b\\"))))

(defn- notify-pane! [pane title body]
  (if (fs/exists? terminal-notifier-app)
    (notify-clickable! pane title body)
    (notify-osc! pane title body)))

(defn wait-for-focus!
  "Blocks until the user has `pane` in front. A no-op without a pane."
  [pane {:keys [title body]}]
  (when (and pane (not (looking-at-pane? pane)))
    (binding [*out* *err*] (println "Waiting for the user to switch to the Claude pane."))
    (notify-pane! pane title body)
    (loop []
      (Thread/sleep 1000)
      (when-not (looking-at-pane? pane) (recur)))))

(defn parse-args [args]
  (loop [[a b & more :as args] args, opts {:title "Ready" :body "Switch to Claude to continue"}]
    (cond
      (empty? args)      opts
      (= "--" a)         (assoc opts :cmd (vec (rest args)))
      (= "--title" a)    (recur more (assoc opts :title b))
      (= "--body" a)     (recur more (assoc opts :body b))
      :else              (assoc opts :error (str "unknown argument: " a)))))

(when (= *file* (System/getProperty "babashka.file"))
  (let [{:keys [cmd error] :as opts} (parse-args *command-line-args*)]
    (when error
      (binding [*out* *err*]
        (println error)
        (println "usage: ,wait-for-focus [--title T] [--body B] [-- CMD...]"))
      (System/exit 2))
    (wait-for-focus! (not-empty (System/getenv "WEZTERM_PANE")) opts)
    (when (seq cmd)
      (System/exit (:exit (apply p/shell {:continue true} cmd))))))
