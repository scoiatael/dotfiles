;; Run with: bb test.clj

(require '[babashka.fs :as fs]
         '[clojure.test :refer [deftest is run-tests]])

(load-file (or (System/getenv "MAIN")
               (str (fs/parent (System/getProperty "babashka.file")) "/main.clj")))

(def listing
  (str "Baiwang invoice failures       #china #gotcha #wooting_server   7e2f0edf-b783-4999-912a-66464cf61c45\n"
       "llm-codegraph                  #cli #llm                        caabd499-2344-4dd7-a9de-72fe04af0a49\n"
       "Untagged note                                                   0b1e2f3a-0000-4000-8000-000000000000\n"
       "Answer in short sentences      #llm_memory                      11111111-2222-4333-8444-555555555555\n"))

(deftest parses-titles-tags-and-ids
  (let [nodes (parse-nodes listing)]
    (is (= 4 (count nodes)))
    (is (= {:title "Baiwang invoice failures"
            :tags #{"china" "gotcha" "wooting_server"}
            :id "7e2f0edf-b783-4999-912a-66464cf61c45"}
           (first nodes)))
    (is (= #{} (:tags (nth nodes 2))))))

(deftest skips-emacs-error-lines
  (is (empty? (parse-nodes "*ERROR*: Unknown message: print-nonl &_cloud&_CLIs c5e79d15-349c-4e93-a0bd-fbf597baf62a\n"))))

(deftest selects-llm-memory-notes-only
  (is (= ["Answer in short sentences"]
         (map :title (select-nodes (parse-nodes listing))))))

(deftest renders-title-and-id-without-tags
  (is (= (str "Org-roam notes for this session — read the relevant ones with `,roam cat <id>` before acting:\n"
              "- Baiwang invoice failures 7e2f0edf-b783-4999-912a-66464cf61c45")
         (render (take 1 (parse-nodes listing))))))

(deftest renders-nothing-without-matches
  (is (nil? (render []))))

(let [{:keys [fail error]} (run-tests)]
  (System/exit (if (zero? (+ fail error)) 0 1)))
