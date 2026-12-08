;; Claude Code SessionStart hook. Prints the titles of org-roam notes tagged
;; :llm_memory:, so the agent knows they exist and reads the relevant ones with `,roam cat`.

(require '[babashka.process :as p]
         '[clojure.string :as str])

(def tag "llm_memory")

(defn roam-listing []
  (try
    (let [{:keys [exit out]} (p/shell {:out :string :err :string :continue true} ",roam")]
      (when (zero? exit) out))
    (catch Exception _ nil)))

;; emacsclient exits 0 even when Emacs signals, and the error text still ends in a node id.
(defn parse-nodes [listing]
  (for [line (str/split-lines listing)
        :when (not (str/starts-with? line "*ERROR*"))
        :let [fields (str/split (str/trim line) #"\s{2,}")
              id (last fields)]
        :when (re-matches #"[0-9a-f]{8}-[0-9a-f-]{27}" id)]
    {:title (first fields)
     :tags (->> (butlast (rest fields))
                (mapcat #(str/split % #"\s+"))
                (keep #(second (re-matches #"#(\S+)" %)))
                set)
     :id id}))

(defn select-nodes [nodes]
  (filter #((:tags %) tag) nodes))

(defn render [nodes]
  (when (seq nodes)
    (str/join "\n"
              (cons "Org-roam notes for this session — read the relevant ones with `,roam cat <id>` before acting:"
                    (for [{:keys [title id]} nodes]
                      (str "- " title " " id))))))

;; Prints nothing when Emacs isn't running, so a session never fails on it.
(when (= *file* (System/getProperty "babashka.file"))
  (some-> (roam-listing) parse-nodes select-nodes render println))
