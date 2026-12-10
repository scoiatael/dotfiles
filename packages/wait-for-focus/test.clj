;; Run with: bb test.clj
;; MAIN overrides the path to main.clj; BIN (optional) enables end-to-end
;; tests against an installed binary. Both are set by default.nix's build.

(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.test :refer [deftest is run-tests testing]])

(load-file (or (System/getenv "MAIN")
               (str (fs/parent (System/getProperty "babashka.file")) "/main.clj")))

(deftest args
  (is (= {:title "Review ready" :body "Ready" :cmd ["gram" "-w" "a b"]}
         (parse-args ["--title" "Review ready" "--body" "Ready" "--" "gram" "-w" "a b"])))
  (is (= "Ready" (:title (parse-args []))))
  (is (nil? (:cmd (parse-args ["--title" "x"]))))
  (is (:error (parse-args ["gram"]))))

(deftest clicking-the-toast-focuses-the-pane
  (let [args (apply hash-map (terminal-notifier-args "7" "T" "B"))]
    (is (= "T" (args "-title")))
    (is (= "wait-for-focus-7" (args "-group")))
    (is (re-find #"wezterm cli activate-pane --pane-id 7$" (args "-execute")))))

(deftest no-pane-means-no-wait
  (is (nil? (wait-for-focus! nil {:title "t" :body "b"}))))

(when-let [bin (System/getenv "BIN")]
  (deftest runs-the-command-outside-wezterm
    (testing "exit status is passed through"
      (is (= 3 (:exit (p/shell {:continue true :extra-env {"WEZTERM_PANE" ""}}
                               bin "--" "sh" "-c" "exit 3")))))
    (testing "bad arguments exit 2"
      (is (= 2 (:exit (p/shell {:continue true :err :string} bin "oops")))))))

(let [{:keys [fail error]} (run-tests)]
  (System/exit (if (zero? (+ fail error)) 0 1)))
