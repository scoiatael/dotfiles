;; Run with: bb test.clj
;; MAIN overrides the path to main.clj; BIN (optional) enables end-to-end
;; tests against an installed binary, with its libexec/agent-shell links
;; beside it. Both are set by default.nix.

(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.string :as str]
         '[clojure.test :refer [deftest is are run-tests testing]])

(load-file (or (System/getenv "MAIN")
               (str (fs/parent (System/getProperty "babashka.file")) "/main.clj")))

(deftest parses-the-shell-invocation
  (is (= {:command "ls" :args nil} (parse-args ["-c" "ls"])))
  (is (= {:command "echo $1" :args ["sh" "x"]} (parse-args ["-c" "echo $1" "sh" "x"])))
  (is (nil? (parse-args [])))
  (is (nil? (parse-args ["-c"])))
  (is (nil? (parse-args ["script.sh"]))))

(deftest refusal-takes-the-first-rule-that-objects
  (with-redefs [rules [(constantly nil)
                       #(when (str/includes? % "rm") "no rm")
                       (constantly "never reached")]]
    (is (= "no rm" (refusal "rm -rf x")))
    (is (= "never reached" (refusal "ls")))))

(deftest parses-options-like-coreutils
  (let [spec {\l :flag \a :flag \n :value}]
    (are [args expected] (= expected (parse-opts spec args))
      ["-la" "x"]         [{\l true \a true} ["x"]]
      ["-n5" "f"]         [{\n "5"} ["f"]]
      ["-n" "5" "f"]      [{\n "5"} ["f"]]
      ["f" "-l"]          [{\l true} ["f"]]
      ["-" "--" "-l"]     [{} ["-" "-l"]]))
  (is (= [{} ["5" "ls" "-la"]] (parse-opts {} ["5" "ls" "-la"] {:stop-at-operand true})))
  (testing "an unknown option is refused, never ignored"
    (is (thrown-with-msg? Exception #"-z is not supported" (parse-opts {\l :flag} ["-lz"])))
    (is (thrown-with-msg? Exception #"--color is not supported" (parse-opts {} ["--color"])))
    (is (thrown-with-msg? Exception #"requires a value" (parse-opts {\n :value} ["-n"])))))

(deftest expands-tr-sets
  (is (= (vec "abc") (expand-set "a-c")))
  (is (= [\newline \tab \-] (expand-set "\\n\\t-")))
  (is (= (vec "0123456789x") (expand-set "[:digit:]x"))))

(deftest applies-chmod-modes
  (are [mode before after] (= after (apply-mode mode before false))
    "755"     "rw-r--r--" "rwxr-xr-x"
    "+x"      "rw-r--r--" "rwxr-xr-x"
    "u+x"     "rw-r--r--" "rwxr--r--"
    "go-r"    "rw-r--r--" "rw-------"
    "a=r,u+w" "rwxrwxrwx" "rw-r--r--")
  (is (= "rwxr-xr-x" (apply-mode "a+X" "rw-r--r--" true))))

(deftest splits-paths-like-dirname-and-basename
  (are [path dir] (= dir (dirname-of path))
    "a/b/c" "a/b", "a/b/" "a", "a" ".", "/a" "/", "/" "/", "a//b" "a")
  (are [path suffix base] (= base (basename-of path suffix))
    "a/b.txt" ".txt" "b", "a/b/" nil "b", "/" nil "/", ".txt" ".txt" ".txt"))

(deftest sorts-lines
  (are [opts lines sorted] (= sorted (sort-lines opts lines))
    {}                     ["b" "a" "c"]           ["a" "b" "c"]
    {\n true}              ["10" "9" "x"]          ["x" "9" "10"]
    {\n true \r true}      ["10" "9"]              ["10" "9"]
    {\h true}              ["1M" "2K" "3"]         ["3" "2K" "1M"]
    {\k "2" \t ","}        ["a,2" "b,1"]           ["b,1" "a,2"]
    {\k "2n"}              ["a 10" "b 9"]          ["b 9" "a 10"]
    {\u true}              ["a" "b" "a"]           ["a" "b"]))

(deftest formats-dates
  (let [epoch (ZonedDateTime/ofInstant (Instant/ofEpochSecond 86400) (ZoneId/of "UTC"))]
    (is (= "1970-01-02 00:00:00 86400" (format-date "%F %T %s" epoch)))
    (is (= "Fri Jan  2 00:00:00 UTC 1970" (format-date "%a %b %e %T %Z %Y" epoch)))
    (is (= "1970-01-02T00:00:00+00:00" (format-date "%FT%T%:z" epoch)))))

(deftest sizes-for-humans
  (are [n s] (= s (human-size n))
    512 "512", 2048 "2.0K", (* 15 1024 1024) "15M"))

(defn sh
  "Runs command through the shell under test in dir, with optional stdin."
  ([bin dir command] (sh bin dir command nil))
  ([bin dir command in]
   (p/shell {:dir (str dir) :in in :out :string :err :string :continue true}
            bin "-c" command)))

(deftest end-to-end
  (when-let [bin (System/getenv "BIN")]
    (let [dir (fs/create-temp-dir)
          run #(sh bin dir %)]
      (testing "the utilities come first on PATH"
        (is (str/ends-with? (:out (run "type -P cat")) "/libexec/agent-shell/cat\n")))
      (testing "an allowed command keeps its output and exit code"
        (let [r (run "echo hi; exit 3")]
          (is (= 3 (:exit r)))
          (is (= "hi\n" (:out r)))))
      (testing "arguments after the command become $0 and $1..."
        (is (= "sh x\n" (:out (p/shell {:out :string} bin "-c" "echo $0 $1" "sh" "x"))))))
    (testing "anything but -c is refused with usage"
      (let [r (p/shell {:err :string :continue true} bin)]
        (is (= 2 (:exit r)))
        (is (str/includes? (:err r) "usage"))))))

(deftest utilities-end-to-end
  (when-let [bin (System/getenv "BIN")]
    (let [dir (fs/create-temp-dir)
          out #(:out (sh bin dir %))]
      (are [command expected] (= expected (out command))
        "printf 'b\\na\\nc\\n' | sort"            "a\nb\nc\n"
        "printf '10\\n9\\n' | sort -rn"            "10\n9\n"
        "printf 'a\\na\\nb\\n' | uniq -c"          "      2 a\n      1 b\n"
        "printf '1\\n2\\n3\\n' | head -n 2"        "1\n2\n"
        "printf '1\\n2\\n3\\n' | head -2"          "1\n2\n"
        "printf '1\\n2\\n3\\n' | tail -n 1"        "3\n"
        "printf '1\\n2\\n3\\n' | tail -n +2"       "2\n3\n"
        "while :; do echo y; done | head -n 1"     "y\n"
        "printf '1\\n2\\n3\\n' | wc -l"            "3\n"
        "echo a:b:c | cut -d: -f2,3"               "b:c\n"
        "echo hello | tr a-z A-Z"                  "HELLO\n"
        "echo 'a   b' | tr -s ' '"                 "a b\n"
        "echo abc | tr -d b"                       "ac\n"
        "echo hi | tee t && cat t"                 "hi\nhi\n"
        "dirname a/b/c; basename a/b.txt .txt"     "a/b\nb\n"
        "date -u +%Y | wc -c"                      "5\n"
        "timeout 5 bash -c 'echo done'"            "done\n"
        "mkdir -p x/y && : > x/y/f && ls x/y"      "f\n"
        "mkdir d && echo 1 > d/f && cp -r d e && cat e/f" "1\n"
        "mv e g && ls"                             "d\ng\nt\nx\n"
        "rm -r d g t x && ls -A"                   ""
        "echo '#!' > s && chmod 644 s && chmod +x s && ls -l s | cut -c1-10" "-rwxr-xr-x\n"
        "d=$(mktemp -d) && test -d $d && echo made" "made\n")
      (testing "a timed-out command is stopped with exit 124"
        (let [start (System/currentTimeMillis)
              r (sh bin dir "timeout 0.3 sleep 10")]
          (is (= 124 (:exit r)))
          (is (< (- (System/currentTimeMillis) start) 5000))))
      (testing "an unsupported option fails with exit 2 and says so"
        (let [r (sh bin dir "ls --color")]
          (is (= 2 (:exit r)))
          (is (str/includes? (:err r) "not supported by agent-shell"))))
      (testing "a missing file is reported like coreutils"
        (let [r (sh bin dir "cat nope")]
          (is (= 1 (:exit r)))
          (is (= "cat: nope: No such file or directory\n" (:err r))))))))

(let [{:keys [fail error]} (run-tests)]
  (when (pos? (+ fail error))
    (System/exit 1)))
