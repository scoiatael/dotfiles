;; A shell for coding agents, set as their bash tool's shell. Called as
;; `agent-shell -c CMD [ARGS...]`, it checks CMD against `rules`, then either
;; replaces itself with `bash -c CMD [ARGS...]` or prints why on stderr and
;; exits 126, so a refusal is never mistaken for the command's own failure.
;;
;; The agents' sandbox refuses to execute Nix's coreutils, so this script also
;; implements the commonly used subset of them. The build links each name in
;; `utils` to this script under libexec/agent-shell, which the shell puts first
;; on PATH; invoked under such a name, the script runs that utility instead.
;; An option a utility does not implement fails with exit 2 rather than being
;; ignored.

(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[clojure.java.io :as io]
         '[clojure.string :as str])

(import '(java.io BufferedInputStream BufferedOutputStream FileOutputStream IOException)
        '(java.nio.file FileAlreadyExistsException Files LinkOption)
        '(java.nio.file.attribute FileTime PosixFileAttributes PosixFilePermissions)
        '(java.security SecureRandom)
        '(java.time Instant ZoneId ZonedDateTime)
        '(java.time.format DateTimeFormatter)
        '(java.util Locale)
        '(java.util.regex Pattern))

;;; Shell

(def rules
  "Functions from a command string to a refusal reason, or nil to let it run."
  [])

(defn refusal [command]
  (some #(% command) rules))

(defn parse-args
  "The command and the arguments after it, or nil unless invoked with -c."
  [[flag command & more]]
  (when (and (= "-c" flag) command)
    {:command command :args more}))

(defn utils-dir
  "Where the build links the utility names, or nil when run from a checkout."
  []
  (let [dir (some-> (System/getProperty "babashka.file")
                    fs/canonicalize fs/parent fs/parent
                    (fs/path "libexec/agent-shell"))]
    (when (and dir (fs/directory? dir))
      (str dir))))

(defn shell-main [args]
  (if-let [{:keys [command args]} (parse-args args)]
    (if-let [reason (refusal command)]
      (do (binding [*out* *err*] (println "agent-shell refused:" reason))
          (System/exit 126))
      (apply p/exec
             {:extra-env (when-let [dir (utils-dir)]
                           {"PATH" (str dir ":" (System/getenv "PATH"))})}
             "bash" "-c" command args))
    (do (binding [*out* *err*] (println "usage: agent-shell -c COMMAND [ARGS...]"))
        (System/exit 2))))

;;; Shared by the utilities

(def stdout (BufferedOutputStream. System/out 65536))

(defn write-str [s]
  (.write stdout (.getBytes (str s) "UTF-8")))

(defn usage-error [msg]
  (ex-info msg {:exit 2}))

(defn unsupported [option]
  (usage-error (str "option " option " is not supported by agent-shell")))

(defn warn [util msg]
  (binding [*out* *err*] (println (str util ": " msg))))

(defn parse-opts
  "Splits args into [opts operands]. spec maps each short option character to
  :flag or :value, and opts maps it to true or the value. Understands clusters
  (-la), attached values (-n5), `--` and a lone `-`. Options may follow
  operands unless stop-at-operand is set, as for commands that run commands."
  ([spec args] (parse-opts spec args {}))
  ([spec args {:keys [stop-at-operand]}]
   (loop [args (seq args), opts {}, operands []]
     (let [[a & more] args]
       (cond
         (nil? args) [opts operands]
         (= "--" a) [opts (into operands more)]
         (or (= "-" a) (not (str/starts-with? a "-")))
         (if stop-at-operand
           [opts (into operands args)]
           (recur more opts (conj operands a)))
         (str/starts-with? a "--") (throw (unsupported a))
         :else
         (let [[opts more]
               (loop [cs (seq (subs a 1)), opts opts, more more]
                 (if-let [c (first cs)]
                   (case (spec c)
                     :flag (recur (next cs) (assoc opts c true) more)
                     :value (let [attached (apply str (next cs))]
                              (cond
                                (seq attached) [(assoc opts c attached) more]
                                more [(assoc opts c (first more)) (next more)]
                                :else (throw (usage-error (str "option -" c " requires a value")))))
                     (throw (unsupported (str "-" c))))
                   [opts more]))]
           (recur more opts operands)))))))

(defn parse-count [what s]
  (if (and s (re-matches #"\d+" s))
    (parse-long s)
    (throw (usage-error (str "invalid number of " what ": '" s "'")))))

(defn parse-duration-ms [s]
  (if-let [[_ n unit] (re-matches #"(\d+(?:\.\d+)?|\.\d+)([smhd]?)" (str s))]
    (long (* (parse-double n) 1000 ({"" 1 "s" 1 "m" 60 "h" 3600 "d" 86400} unit)))
    (throw (usage-error (str "invalid time interval '" s "'")))))

(defn unreadable [file]
  (cond (= "-" file) nil
        (not (fs/exists? file)) "No such file or directory"
        (fs/directory? file) "Is a directory"))

(defn each-input
  "Calls f with each file name and an open input stream, `-` and no files
  meaning stdin, reporting unreadable files as coreutils does. Returns the
  exit code."
  [util files f]
  (reduce (fn [code file]
            (if-let [err (unreadable file)]
              (do (warn util (str file ": " err)) 1)
              (do (if (= "-" file)
                    (f file System/in)
                    (with-open [in (io/input-stream (fs/file file))] (f file in)))
                  code)))
          0
          (or (seq files) ["-"])))

(defn read-lines
  "Every line of the inputs without terminators, and the exit code."
  [util files]
  (let [acc (atom [])
        code (each-input util files
                         (fn [_ in]
                           (let [s (slurp in)]
                             (when (seq s) (swap! acc into (str/split-lines s))))))]
    [@acc code]))

(defn lines-of
  "Lines of s, each keeping its newline."
  [s]
  (re-seq #"[^\n]*\n|[^\n]+" s))

(defn numeric-shorthand
  "Rewrites head and tail's obsolete -NUM form to -n NUM."
  [args]
  (mapcat #(if (re-matches #"-\d+" %) ["-n" (subs % 1)] [%]) args))

(defn file-header [started? file]
  (write-str (str (when started? "\n") "==> " file " <==\n")))

(defn human-size [n]
  (loop [v (double n), [unit & more] ["" "K" "M" "G" "T" "P"]]
    (cond
      (and (>= v 1024) (seq more)) (recur (/ v 1024) more)
      (= "" unit) (str n)
      (< v 10) (format "%.1f%s" v unit)
      :else (format "%d%s" (long (Math/ceil v)) unit))))

(def nofollow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(defn attrs ^PosixFileAttributes [path]
  (Files/readAttributes (fs/path path) PosixFileAttributes ^"[Ljava.nio.file.LinkOption;" nofollow))

(defn destinations
  "Pairs each source with where it lands: inside dest when dest is an existing
  directory, at dest itself when there is one source."
  [operands]
  (when (< (count operands) 2)
    (throw (usage-error "missing destination operand")))
  (let [sources (butlast operands)
        dest (last operands)]
    (cond
      (fs/directory? dest) (map (fn [s] [s (fs/path dest (fs/file-name s))]) sources)
      (next sources) (throw (usage-error (str "target '" dest "' is not a directory")))
      :else [[(first sources) dest]])))

;;; Reading and filtering text

(defn cat-cmd [args]
  (let [[opts files] (parse-opts {\n :flag} args)
        n (atom 0)]
    (each-input "cat" files
                (fn [_ in]
                  (if (opts \n)
                    (doseq [line (line-seq (io/reader in))]
                      (println (format "%6d\t%s" (swap! n inc) line)))
                    (io/copy in stdout))))))

(defn head-cmd [args]
  (let [[opts files] (parse-opts {\n :value \c :value} (numeric-shorthand args))
        byte-limit (some->> (opts \c) (parse-count "bytes"))
        line-limit (parse-count "lines" (opts \n "10"))
        started (atom false)]
    (each-input "head" files
                (fn [file in]
                  (when (next files) (file-header @started file))
                  (reset! started true)
                  (let [in (BufferedInputStream. in)]
                    (loop [seen 0, newlines 0]
                      (when (if byte-limit (< seen byte-limit) (< newlines line-limit))
                        (let [b (.read in)]
                          (when-not (neg? b)
                            (.write stdout b)
                            (recur (inc seen) (if (= 10 b) (inc newlines) newlines)))))))))))

(defn tail-cmd [args]
  (let [[opts files] (parse-opts {\n :value \c :value} (numeric-shorthand args))
        n (opts \n "10")
        from-start? (str/starts-with? n "+")
        line-count (parse-count "lines" (cond-> n from-start? (subs 1)))
        byte-limit (some->> (opts \c) (parse-count "bytes"))
        started (atom false)]
    (each-input "tail" files
                (fn [file in]
                  (when (next files) (file-header @started file))
                  (reset! started true)
                  (if byte-limit
                    (let [bs (.readAllBytes in)
                          start (max 0 (- (alength bs) byte-limit))]
                      (.write stdout bs start (- (alength bs) start)))
                    (let [lines (lines-of (slurp in))]
                      (write-str (apply str (if from-start?
                                              (drop (max 0 (dec line-count)) lines)
                                              (take-last line-count lines))))))))))

(defn wc-cmd [args]
  (let [[opts files] (parse-opts {\l :flag \w :flag \m :flag \c :flag} args)
        chosen (or (seq (filter opts [\l \w \m \c])) [\l \w \c])
        rows (atom [])
        code (each-input "wc" files
                         (fn [file in]
                           (let [bs (.readAllBytes in)
                                 s (String. bs "UTF-8")]
                             (swap! rows conj [(when-not (= "-" file) file)
                                               {\l (count (filter #(= 10 %) bs))
                                                \w (count (re-seq #"\S+" s))
                                                \m (.codePointCount s 0 (count s))
                                                \c (alength bs)}]))))
        all-rows (cond-> @rows
                   (next @rows) (conj ["total" (apply merge-with + (map second @rows))]))
        bare? (and (= 1 (count chosen)) (= 1 (count all-rows)))]
    (doseq [[file counts] all-rows]
      (println (str/join " " (cond-> (mapv #(if bare? (str (counts %)) (format "%7d" (counts %))) chosen)
                               file (conj file)))))
    code))

(defn leading-number [s]
  (if-let [[m] (re-find #"^\s*-?(\d+\.?\d*|\.\d+)" s)]
    (parse-double (str/trim m))
    0.0))

(defn human-number [s]
  (if-let [[_ n unit] (re-find #"^\s*(-?\d+(?:\.\d+)?)([KMGTPE]?)" s)]
    (* (parse-double n) (Math/pow 1024 (str/index-of " KMGTPE" (if (= "" unit) " " unit))))
    0.0))

(defn sort-key
  "The key flags and a function extracting the -k field range of a line, with
  fields split on sep or on runs of blanks."
  [k sep]
  (if-not k
    ["" identity]
    (let [[_ start flags1 end flags2]
          (or (re-matches #"(\d+)(?:\.\d+)?([a-zA-Z]*)(?:,(\d+)(?:\.\d+)?([a-zA-Z]*))?" k)
              (throw (usage-error (str "invalid key '" k "'"))))
          flags (str flags1 flags2)
          start (parse-long start)
          end (some-> end parse-long)]
      (when-let [bad (re-find #"[^bfhnr]" flags)]
        (throw (unsupported (str "key flag " bad))))
      [flags
       (fn [line]
         (let [fields (if sep
                        (str/split line (re-pattern (Pattern/quote sep)) -1)
                        (str/split (str/triml line) #"\s+"))]
           (->> fields
                (drop (dec start))
                (take (if end (inc (- end start)) Long/MAX_VALUE))
                (str/join (or sep " ")))))])))

(defn sort-lines [opts lines]
  (let [[key-flags key-of] (sort-key (opts \k) (opts \t))
        flag? (fn [c] (or (opts c) (str/includes? key-flags (str c))))
        key-of (if (flag? \f) (comp str/lower-case key-of) key-of)
        value-of (cond (flag? \n) (comp leading-number key-of)
                       (flag? \h) (comp human-number key-of)
                       :else key-of)
        cmp (fn [a b]
              (let [c (compare (value-of a) (value-of b))]
                (if (zero? c) (compare a b) c)))
        sorted (sort (if (flag? \r) #(cmp %2 %1) cmp) lines)]
    (if (opts \u)
      (map first (partition-by value-of sorted))
      sorted)))

(defn sort-cmd [args]
  (let [[opts files] (parse-opts {\r :flag \n :flag \h :flag \u :flag \f :flag
                                  \k :value \t :value}
                                 args)
        [lines code] (read-lines "sort" files)]
    (doseq [line (sort-lines opts lines)]
      (println line))
    code))

(defn uniq-cmd [args]
  (let [[opts files] (parse-opts {\c :flag \d :flag \u :flag \i :flag} args)
        _ (when (next files)
            (throw (usage-error "an output file operand is not supported by agent-shell")))
        [lines code] (read-lines "uniq" files)
        same (if (opts \i) str/lower-case identity)]
    (doseq [group (partition-by same lines)
            :let [n (count group)]
            :when (cond (opts \d) (> n 1)
                        (opts \u) (= n 1)
                        :else true)]
      (println (if (opts \c) (format "%7d %s" n (first group)) (first group))))
    code))

(defn parse-list
  "A predicate on 1-based positions from a cut LIST such as 1,3-5,7-."
  [s]
  (let [ranges (doall
                (for [part (str/split s #",")]
                  (if-let [[_ from to] (re-matches #"(\d*)-(\d*)" part)]
                    [(if (seq from) (parse-long from) 1)
                     (if (seq to) (parse-long to) Long/MAX_VALUE)]
                    (if-let [n (parse-long part)]
                      [n n]
                      (throw (usage-error (str "invalid list '" s "'")))))))]
    (fn [i] (some (fn [[a b]] (<= a i b)) ranges))))

(defn cut-cmd [args]
  (let [[opts files] (parse-opts {\d :value \f :value \c :value \b :value \s :flag} args)
        delim (opts \d "\t")
        _ (when (not= 1 (count delim))
            (throw (usage-error "the delimiter must be a single character")))
        char-list (or (opts \c) (opts \b))
        cut-line
        (cond
          char-list
          (let [selected? (parse-list char-list)]
            (fn [line] (apply str (keep-indexed #(when (selected? (inc %1)) %2) line))))

          (opts \f)
          (let [selected? (parse-list (opts \f))
                splitter (re-pattern (Pattern/quote delim))]
            (fn [line]
              (if (str/includes? line delim)
                (str/join delim (keep-indexed #(when (selected? (inc %1)) %2)
                                              (str/split line splitter -1)))
                (when-not (opts \s) line))))

          :else (throw (usage-error "one of -f, -c or -b is required")))]
    (each-input "cut" files
                (fn [_ in]
                  (doseq [line (line-seq (io/reader in))]
                    (some-> (cut-line line) println))))))

(def char-classes
  {"alpha" "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ"
   "upper" "ABCDEFGHIJKLMNOPQRSTUVWXYZ"
   "lower" "abcdefghijklmnopqrstuvwxyz"
   "digit" "0123456789"
   "alnum" "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"
   "xdigit" "0123456789ABCDEFabcdef"
   "space" " \t\n\r\f\u000b"
   "blank" " \t"
   "punct" "!\"#$%&'()*+,-./:;<=>?@[\\]^_`{|}~"})

(def escapes
  {\n \newline \t \tab \r \return \f \formfeed \v (char 11) \a (char 7) \b \backspace})

(defn expand-set
  "The characters a tr SET names, with ranges, [:class:] names and backslash
  escapes expanded."
  [s]
  (loop [i 0, out []]
    (if (>= i (count s))
      out
      (let [class-end (when (str/starts-with? (subs s i) "[:") (str/index-of s ":]" i))
            [c next-i] (if (and (= \\ (nth s i)) (< (inc i) (count s)))
                         [(escapes (nth s (inc i)) (nth s (inc i))) (+ i 2)]
                         [(nth s i) (inc i)])]
        (cond
          class-end
          (recur (+ class-end 2)
                 (into out (or (char-classes (subs s (+ i 2) class-end))
                               (throw (usage-error (str "invalid character class in '" s "'"))))))

          (and (< (inc next-i) (count s)) (= \- (nth s next-i)))
          (let [to (nth s (inc next-i))]
            (when (< (int to) (int c))
              (throw (usage-error (str "range " c "-" to " is in reverse order"))))
            (recur (+ next-i 2) (into out (map char (range (int c) (inc (int to)))))))

          :else (recur next-i (conj out c)))))))

(defn tr-cmd [args]
  (let [[opts sets] (parse-opts {\d :flag \s :flag} args)
        [set1 set2] (map expand-set sets)
        _ (when-not (and (<= 1 (count sets) 2)
                         (or set2 (opts \d) (opts \s))
                         (or (nil? set2) (seq set2)))
            (throw (usage-error "expected SET1 SET2, or one set with -d or -s")))
        delete (when (opts \d) (set set1))
        mapping (when (and set2 (not (opts \d)))
                  (zipmap set1 (concat set2 (repeat (peek set2)))))
        squeeze (when (opts \s) (set (or set2 set1)))
        rdr (io/reader System/in)
        buf (char-array 8192)]
    (loop [prev nil]
      (let [n (.read rdr buf)]
        (when (pos? n)
          (let [sb (StringBuilder.)
                prev (reduce (fn [prev c]
                               (if (and delete (delete c))
                                 prev
                                 (let [c (if mapping (mapping c c) c)]
                                   (if (and squeeze (= c prev) (squeeze c))
                                     prev
                                     (do (.append sb c) c)))))
                             prev
                             (take n buf))]
            (print (str sb))
            (recur prev)))))
    0))

;;; Files and directories

(def recent-time (DateTimeFormatter/ofPattern "MMM ppd HH:mm" Locale/ENGLISH))
(def old-time (DateTimeFormatter/ofPattern "MMM ppd  yyyy" Locale/ENGLISH))

(defn ls-time [^FileTime t]
  (let [zdt (ZonedDateTime/ofInstant (.toInstant t) (ZoneId/systemDefault))
        half-year-ms (* 1000 60 60 24 182)
        recent? (< (abs (- (System/currentTimeMillis) (.toMillis t))) half-year-ms)]
    (.format zdt (if recent? recent-time old-time))))

(defn long-lines [opts entries]
  (when (seq entries)
    (let [rows (for [[label path] entries
                     :let [a (attrs path)
                           link? (.isSymbolicLink a)]]
                 [(str (cond link? "l" (.isDirectory a) "d" :else "-")
                       (PosixFilePermissions/toString (.permissions a)))
                  (.getName (.owner a))
                  (.getName (.group a))
                  (if (opts \h) (human-size (.size a)) (str (.size a)))
                  (ls-time (.lastModifiedTime a))
                  (cond-> label link? (str " -> " (fs/read-link path)))])
          [_ owner-w group-w size-w] (apply map (fn [& col] (apply max (map count col))) rows)]
      (for [[mode owner group size time label] rows]
        (format (str "%s %-" owner-w "s %-" group-w "s %" size-w "s %s %s")
                mode owner group size time label)))))

(defn ls-sort [opts entries]
  (let [by-name (sort-by first entries)
        sorted (cond
                 (opts \t) (sort-by #(- (.toMillis (.lastModifiedTime (attrs (second %))))) by-name)
                 (opts \S) (sort-by #(- (.size (attrs (second %)))) by-name)
                 :else by-name)]
    (cond-> sorted (opts \r) reverse)))

(defn dir-entries [opts dir]
  (let [children (for [path (fs/list-dir dir)
                       :let [label (str (fs/file-name path))]
                       :when (or (opts \a) (opts \A) (not (str/starts-with? label ".")))]
                   [label path])]
    (cond->> children
      (opts \a) (concat [["." (fs/path dir ".")] [".." (fs/path dir "..")]]))))

(defn ls-cmd [args]
  (let [[opts operands] (parse-opts (zipmap "aAlh1dtrS" (repeat :flag)) args)
        operands (or (seq operands) ["."])
        exists? #(fs/exists? % {:nofollow-links true})
        listed-as-dir? #(and (not (opts \d)) (fs/directory? %))
        present (filter exists? operands)
        files (remove listed-as-dir? present)
        dirs (filter listed-as-dir? present)
        show (fn [entries]
               (doseq [line (if (opts \l) (long-lines opts entries) (map first entries))]
                 (println line)))]
    (doseq [m (remove exists? operands)]
      (warn "ls" (str "cannot access '" m "': No such file or directory")))
    (when (seq files)
      (show (ls-sort opts (map (fn [f] [f (fs/path f)]) files))))
    (doseq [[i dir] (map-indexed vector dirs)]
      (when (or (seq files) (pos? i)) (println))
      (when (next operands) (println (str dir ":")))
      (show (ls-sort opts (dir-entries opts dir))))
    (if (every? exists? operands) 0 2)))

(defn mkdir-cmd [args]
  (let [[opts dirs] (parse-opts {\p :flag} args)]
    (when (empty? dirs) (throw (usage-error "missing operand")))
    (reduce (fn [code dir]
              (let [fail (fn [why] (warn "mkdir" (str "cannot create directory '" dir "': " why)) 1)]
                (cond
                  (opts \p) (do (fs/create-dirs dir) code)
                  (fs/exists? dir) (fail "File exists")
                  (not (fs/exists? (fs/parent (fs/absolutize dir)))) (fail "No such file or directory")
                  :else (do (fs/create-dir dir) code))))
            0 dirs)))

(defn protected-path? [path]
  (or (#{"." ".."} (str (fs/file-name path)))
      (= "/" (str (fs/normalize (fs/absolutize path))))))

(defn rm-cmd [args]
  (let [[opts paths] (parse-opts {\r :flag \R :flag \f :flag \d :flag} args)
        recursive? (or (opts \r) (opts \R))
        nofollow-opts {:nofollow-links true}]
    (when (and (empty? paths) (not (opts \f))) (throw (usage-error "missing operand")))
    (reduce (fn [code path]
              (let [fail (fn [why] (warn "rm" (str "cannot remove '" path "': " why)) 1)
                    dir? (fs/directory? path nofollow-opts)]
                (cond
                  (protected-path? path) (fail "refusing to remove '.', '..' or '/'")
                  (not (fs/exists? path nofollow-opts)) (if (opts \f) code (fail "No such file or directory"))
                  (and dir? recursive?) (do (fs/delete-tree path) code)
                  (and dir? (opts \d) (empty? (fs/list-dir path))) (do (fs/delete path) code)
                  dir? (fail "Is a directory")
                  :else (do (fs/delete path) code))))
            0 paths)))

(defn cp-cmd [args]
  (let [[opts operands] (parse-opts {\r :flag \R :flag \a :flag \p :flag \f :flag \n :flag} args)
        recursive? (some opts [\r \R \a])
        copy-opts {:replace-existing true :copy-attributes (boolean (some opts [\a \p]))}]
    (reduce (fn [code [src dest]]
              (cond
                (not (fs/exists? src))
                (do (warn "cp" (str "cannot stat '" src "': No such file or directory")) 1)

                (fs/directory? src)
                (if recursive?
                  (do (fs/copy-tree src dest copy-opts) code)
                  (do (warn "cp" (str "-r not specified; omitting directory '" src "'")) 1))

                (and (opts \n) (fs/exists? dest)) code
                :else (do (fs/copy src dest copy-opts) code)))
            0 (destinations operands))))

(defn mv-cmd [args]
  (let [[opts operands] (parse-opts {\f :flag \n :flag} args)
        exists? #(fs/exists? % {:nofollow-links true})]
    (reduce (fn [code [src dest]]
              (cond
                (not (exists? src))
                (do (warn "mv" (str "cannot stat '" src "': No such file or directory")) 1)

                (and (opts \n) (exists? dest)) code
                :else (do (fs/move src dest {:replace-existing true}) code)))
            0 (destinations operands))))

(def perm-bits "rwxrwxrwx")

(defn apply-mode
  "The permission string, like rw-r--r--, that mode turns perms into."
  [mode perms dir?]
  (if (re-matches #"[0-7]{3,4}" mode)
    (apply str (for [digit (take-last 3 mode)
                     [bit c] [[4 \r] [2 \w] [1 \x]]]
                 (if (pos? (bit-and (- (int digit) (int \0)) bit)) c \-)))
    (reduce (fn [perms clause]
              (let [[_ who op what] (or (re-matches #"([ugoa]*)([-+=])([rwxX]*)" clause)
                                        (throw (usage-error (str "invalid mode '" mode "'"))))
                    who (if (or (= "" who) (str/includes? who "a")) "ugo" who)
                    exec? (or (str/includes? what "x")
                              (and (str/includes? what "X") (or dir? (str/includes? perms "x"))))
                    wanted (cond-> (set (remove #{\X} what)) exec? (conj \x))]
                (apply str (map-indexed
                            (fn [i c]
                              (let [perm (nth perm-bits i)]
                                (cond
                                  (not (str/includes? who (str (nth "ugo" (quot i 3))))) c
                                  (= "+" op) (if (wanted perm) perm c)
                                  (= "-" op) (if (wanted perm) \- c)
                                  :else (if (wanted perm) perm \-))))
                            perms))))
            perms
            (str/split mode #","))))

(defn chmod-cmd [args]
  (let [;; `chmod -x f` is a mode, not an option
        args (map #(if (re-matches #"-[rwxX]+" %) (str "a" %) %) args)
        [opts [mode & paths]] (parse-opts {\R :flag} args)]
    (when (empty? paths) (throw (usage-error "missing operand")))
    (doseq [path paths
            target (if (and (opts \R) (fs/directory? path))
                     (cons (fs/path path) (fs/glob path "**" {:hidden true}))
                     [(fs/path path)])]
      (fs/set-posix-file-permissions
       target
       (apply-mode mode (fs/posix->str (fs/posix-file-permissions target)) (fs/directory? target))))
    0))

(defn mktemp-cmd [args]
  (let [[opts [template]] (parse-opts {\d :flag \t :flag \p :value \q :flag} args)
        dir (cond (opts \p) (opts \p)
                  (or (opts \t) (nil? template)) (or (System/getenv "TMPDIR") "/tmp"))
        template (or template "tmp.XXXXXXXXXX")
        xs (count (re-find #"XXX+$" template))
        alphabet "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789"
        rnd (SecureRandom.)]
    (when (zero? xs) (throw (usage-error (str "too few X's in template '" template "'"))))
    (loop [attempt 0]
      (let [leaf (str (subs template 0 (- (count template) xs))
                      (apply str (repeatedly xs #(nth alphabet (.nextInt rnd (count alphabet))))))
            path (if dir (fs/path dir leaf) (fs/path leaf))
            created (try (if (opts \d) (fs/create-dir path) (fs/create-file path))
                         path
                         (catch FileAlreadyExistsException _ nil))]
        (cond
          created (do (println (str created)) 0)
          (< attempt 100) (recur (inc attempt))
          :else (throw (ex-info "could not find an unused name" {:exit 1})))))))

;;; Paths

(defn strip-trailing-slashes [s]
  (if (re-matches #"/+" s) "/" (str/replace s #"/+$" "")))

(defn dirname-of [s]
  (let [s (strip-trailing-slashes s)
        i (str/last-index-of s "/")]
    (cond
      (= "/" s) "/"
      (nil? i) "."
      :else (let [d (strip-trailing-slashes (subs s 0 i))]
              (if (= "" d) "/" d)))))

(defn basename-of [s suffix]
  (let [s (strip-trailing-slashes s)
        b (if (= "/" s) "/" (subs s (inc (or (str/last-index-of s "/") -1))))]
    (if (and suffix (not= b suffix) (str/ends-with? b suffix))
      (subs b 0 (- (count b) (count suffix)))
      b)))

(defn dirname-cmd [args]
  (let [[_ names] (parse-opts {} args)]
    (when (empty? names) (throw (usage-error "missing operand")))
    (doseq [n names] (println (dirname-of n)))
    0))

(defn basename-cmd [args]
  (let [[opts operands] (parse-opts {\a :flag \s :value} args)
        [names suffix] (if (or (opts \a) (opts \s))
                         [operands (opts \s)]
                         [(take 1 operands) (second operands)])]
    (when (empty? names) (throw (usage-error "missing operand")))
    (doseq [n names] (println (basename-of n suffix)))
    0))

(defn parent-exists? [path]
  (fs/exists? (or (fs/parent (fs/absolutize path)) "/")))

(defn realpath-cmd [args]
  (let [[opts paths] (parse-opts {\e :flag \m :flag \s :flag \q :flag} args)]
    (reduce (fn [code path]
              (if (cond (opts \m) true
                        (opts \e) (fs/exists? path)
                        :else (parent-exists? path))
                (do (println (str (if (opts \s)
                                    (fs/normalize (fs/absolutize path))
                                    (fs/canonicalize path))))
                    code)
                (do (warn "realpath" (str path ": No such file or directory")) 1)))
            0 paths)))

(defn tee-cmd [args]
  (let [[opts files] (parse-opts {\a :flag \i :flag} args)
        outs (mapv #(FileOutputStream. (str %) (boolean (opts \a))) files)
        buf (byte-array 8192)]
    (try
      (loop []
        (let [n (.read System/in buf)]
          (when (pos? n)
            (.write stdout buf 0 n)
            (.flush stdout)
            (doseq [^FileOutputStream o outs] (.write o buf 0 n))
            (recur))))
      (finally (doseq [^FileOutputStream o outs] (.close o))))
    0))

;;; Time and processes

(defn date-fmt [pattern]
  (let [f (DateTimeFormatter/ofPattern pattern Locale/ENGLISH)]
    #(.format ^ZonedDateTime % f)))

(def directives
  {\Y (date-fmt "yyyy") \y (date-fmt "yy") \m (date-fmt "MM") \d (date-fmt "dd")
   \e (date-fmt "ppd") \H (date-fmt "HH") \I (date-fmt "hh") \k (date-fmt "ppH")
   \l (date-fmt "pph") \M (date-fmt "mm") \S (date-fmt "ss") \p (date-fmt "a")
   \a (date-fmt "EEE") \A (date-fmt "EEEE") \b (date-fmt "MMM") \h (date-fmt "MMM")
   \B (date-fmt "MMMM") \j (date-fmt "DDD") \Z (date-fmt "zzz") \z (date-fmt "xx")
   \F (date-fmt "yyyy-MM-dd") \T (date-fmt "HH:mm:ss") \R (date-fmt "HH:mm")
   \D (date-fmt "MM/dd/yy") \c (date-fmt "EEE MMM ppd HH:mm:ss yyyy")
   \s #(str (.toEpochSecond ^ZonedDateTime %))
   \N #(format "%09d" (.getNano ^ZonedDateTime %))
   \u #(str (.getValue (.getDayOfWeek ^ZonedDateTime %)))
   \w #(str (mod (.getValue (.getDayOfWeek ^ZonedDateTime %)) 7))
   \n (constantly "\n") \t (constantly "\t") \% (constantly "%")})

(def colon-offset (date-fmt "xxx"))

(defn format-date [fmt zdt]
  (let [sb (StringBuilder.)
        n (count fmt)]
    (loop [i 0]
      (when (< i n)
        (let [c (nth fmt i)
              d (when (< (inc i) n) (nth fmt (inc i)))]
          (cond
            (not= \% c) (do (.append sb c) (recur (inc i)))
            (and (= \: d) (< (+ i 2) n) (= \z (nth fmt (+ i 2))))
            (do (.append sb (colon-offset zdt)) (recur (+ i 3)))
            :else
            (do (.append sb (if-let [f (directives d)]
                              (f zdt)
                              (throw (unsupported (str "format %" d)))))
                (recur (+ i 2)))))))
    (str sb)))

(defn date-cmd [args]
  (let [[opts [operand]] (parse-opts {\u :flag} args)
        zone (if (opts \u) (ZoneId/of "UTC") (ZoneId/systemDefault))
        fmt (cond
              (nil? operand) "%a %b %e %T %Z %Y"
              (str/starts-with? operand "+") (subs operand 1)
              :else (throw (usage-error "setting the date is not supported")))]
    (println (format-date fmt (ZonedDateTime/ofInstant (Instant/now) zone)))
    0))

(defn sleep-cmd [args]
  (let [[_ durations] (parse-opts {} args)]
    (when (empty? durations) (throw (usage-error "missing operand")))
    (Thread/sleep (long (reduce + (map parse-duration-ms durations))))
    0))

(defn timeout-cmd [args]
  (let [[opts [duration & command]] (parse-opts {\s :value \k :value} args {:stop-at-operand true})
        _ (when (empty? command) (throw (usage-error "missing command")))
        limit (parse-duration-ms duration)
        kill-after (some-> (opts \k) parse-duration-ms)
        signal (str/replace (str/upper-case (opts \s "TERM")) #"^SIG" "")
        _ (when-not (#{"TERM" "KILL" "15" "9"} signal)
            (throw (usage-error (str "signal " signal " is not supported; use TERM or KILL"))))
        proc (try (apply p/process {:inherit true} command)
                  (catch IOException _ nil))]
    (cond
      (nil? proc)
      (do (warn "timeout" (str "failed to run command '" (first command) "': No such file or directory"))
          127)

      (not= ::timed-out (deref proc limit ::timed-out))
      (:exit @proc)

      :else
      (do (if (#{"KILL" "9"} signal)
            (.destroyForcibly ^Process (:proc proc))
            (p/destroy-tree proc))
          (when (and kill-after (= ::timed-out (deref proc kill-after ::timed-out)))
            (.destroyForcibly ^Process (:proc proc)))
          @proc
          124))))

;;; Dispatch

(def utils
  {"basename" basename-cmd
   "cat" cat-cmd
   "chmod" chmod-cmd
   "cp" cp-cmd
   "cut" cut-cmd
   "date" date-cmd
   "dirname" dirname-cmd
   "head" head-cmd
   "ls" ls-cmd
   "mkdir" mkdir-cmd
   "mktemp" mktemp-cmd
   "mv" mv-cmd
   "realpath" realpath-cmd
   "rm" rm-cmd
   "sleep" sleep-cmd
   "sort" sort-cmd
   "tail" tail-cmd
   "tee" tee-cmd
   "timeout" timeout-cmd
   "tr" tr-cmd
   "uniq" uniq-cmd
   "wc" wc-cmd})

(defn run-util
  "Runs a utility and exits with its code: 2 for a usage error, 141 when the
  reader of its output went away, as for a SIGPIPE."
  [util args]
  (System/exit
   (try
     (or ((utils util) args) 0)
     (catch clojure.lang.ExceptionInfo e
       (warn util (ex-message e))
       (:exit (ex-data e) 1))
     (catch Exception e
       (if (str/includes? (str (ex-message e)) "Broken pipe")
         141
         (do (warn util (str (.getSimpleName (class e)) ": " (ex-message e))) 1)))
     (finally
       (try (flush) (.flush stdout) (catch Exception _ nil))))))

(defn -main [args]
  (let [invoked-as (some-> (System/getProperty "babashka.file") fs/file-name str)]
    (cond
      (contains? utils invoked-as) (run-util invoked-as args)
      (= ["--list-utils"] args) (doseq [u (sort (keys utils))] (println u))
      :else (shell-main args))))

(when (= *file* (System/getProperty "babashka.file"))
  (-main *command-line-args*))
