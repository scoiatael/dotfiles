;; Claude Code SessionStart hook. Prints the titles of org-roam notes tagged
;; :llm_memory: or with the current repo's name, so the agent knows they exist
;; and reads the relevant ones with `,roam cat`.

(require '[babashka.fs :as fs]
         '[babashka.process :as p]
         '[cheshire.core :as json]
         '[clojure.string :as str])

(def global-tag "llm_memory")

;; Org tags allow only letters, digits, _ and @, so wooting-server becomes wooting_server.
(defn tag-for [repo-name]
  (-> repo-name
      (str/replace #"\.git$" "")
      (str/replace #"[^A-Za-z0-9_@]" "_")))

(defn sh-out [dir & args]
  (try
    (let [{:keys [exit out]} (apply p/shell {:dir dir :out :string :err :string :continue true} args)]
      (when (zero? exit) (str/trim out)))
    (catch Exception _ nil)))

;; The remote name is the same in the clone and in every worktree, unlike the directory.
(defn repo-name [dir]
  (or (some-> (sh-out dir "git" "remote" "get-url" "origin") (str/split #"[/:]") last not-empty)
      (some-> (sh-out dir "git" "rev-parse" "--show-toplevel") fs/file-name str)))

(defn parse-nodes [listing]
  (for [line (str/split-lines listing)
        :let [fields (str/split (str/trim line) #"\s{2,}")
              id (last fields)]
        :when (re-matches #"[0-9a-f]{8}-[0-9a-f-]{27}" id)]
    {:title (first fields)
     :tags (->> (butlast (rest fields))
                (mapcat #(str/split % #"\s+"))
                (keep #(second (re-matches #"#(\S+)" %)))
                set)
     :id id}))

(defn select-nodes [nodes tags]
  (filter #(some (:tags %) tags) nodes))

(defn render [nodes]
  (when (seq nodes)
    (str/join "\n"
              (cons "Org-roam notes for this session — read the relevant ones with `,roam cat <id>` before acting:"
                    (for [{:keys [title id]} nodes]
                      (str "- " title " " id))))))

(defn index [dir]
  (let [tags (cond-> #{global-tag}
               dir (into (some-> (repo-name dir) tag-for vector)))]
    (some-> (sh-out (or dir ".") ",roam") parse-nodes (select-nodes tags) render)))

;; Prints nothing when Emacs isn't running, so a session never fails on it.
(when (= *file* (System/getProperty "babashka.file"))
  (let [input (try (json/parse-string (slurp *in*) true) (catch Exception _ nil))]
    (some-> (index (:cwd input)) println)))
