(ns plans-check-hook
  "PostToolUse hook helper: run `plans check --json` after an edit to a plan node.

  Invoked by plans-check-hook.sh once the written path is known to be a node
  under a plan root:

    bb <scripts-dir>/plans_check_hook.clj <project root> <plan root> <node path within it>

  with the hook's JSON input on stdin. Invokes the Nix-packaged `plans` CLI
  (from `PLANS_BIN` when set, else `plans` on `PATH`).

  Everything above `;; The shell` is pure: it takes values and returns new ones."
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clj-yaml.core :as yaml]
            [clojure.string :as str]))

(def skill "software-design-declarative-plan-graph")
(def session-id-re #"^[A-Za-z0-9_-]{1,128}$")
(def index-prefix-re #"^(\d+)\s+(.*)$")
(def reserved-data-dirs #{"_data" "data"})
(def overview-stems #{"_0-overview" "goal"})
(def decisions-file-re #"^_.*-decisions\.md$")

;; The pure core

(defn readme-file?
  "Return true when `path` is a `README.md`/`readme.md` overview file (case-insensitive)."
  [path]
  (= "readme.md" (str/lower-case (fs/file-name path))))

(defn decisions-file?
  "Return true when `path` is a `_*-decisions.md` rationale file (case-insensitive)."
  [path]
  (boolean (re-matches decisions-file-re (str/lower-case (fs/file-name path)))))

(defn data-path?
  "Return true when `rest-path` (relative to the plans root) has a `_data` or `data` directory segment inside a plan."
  [rest-path]
  (let [parts (str/split (str/replace (str rest-path) "\\" "/") #"/")]
    (when (> (count parts) 2)
      (boolean (some reserved-data-dirs (subvec parts 1 (dec (count parts))))))))

(defn non-node-path?
  "Return true when `rest-path` is an exempted non-node document (`README.md`, `<plan>/**/_*-decisions.md`, or `<plan>/**/_data/**`)."
  [rest-path]
  (let [parts (str/split (str/replace (str rest-path) "\\" "/") #"/")]
    (or (readme-file? rest-path)
        (data-path? rest-path)
        (and (> (count parts) 1) (decisions-file? rest-path)))))

(defn derive-id
  "Derive a node slug from a filename stem: strip an optional leading `NN ` index and turn spaces to dashes."
  [stem]
  (let [base (if-let [[_ _ rest-name] (re-matches index-prefix-re stem)]
               rest-name
               stem)]
    (-> base str/trim (str/replace #"\s+" "-") str/lower-case)))

(defn overview-stem?
  "Return true when `stem` is a fractal overview/goal filename stem (`_0-overview` or `goal`, case-insensitive)."
  [stem]
  (contains? overview-stems (str/lower-case stem)))

(defn derive-node-slug
  "Derive a node slug from `rest-path` (relative to the plans root) and `stem`."
  [rest-path stem]
  (if (overview-stem? stem)
    (let [parts (str/split (str/replace (str rest-path) "\\" "/") #"/")
          parent-dirs (if (> (count parts) 2)
                        (subvec parts 1 (dec (count parts)))
                        [])]
      (if (empty? parent-dirs)
        "goal"
        (str (str/join "-" (map derive-id parent-dirs)) "-goal")))
    (derive-id stem)))

(defn extract-explicit-id
  "Extract an explicit frontmatter `id` from raw Markdown text, or return nil."
  [text]
  (let [lines (str/split-lines (or text ""))]
    (when (and (seq lines) (= "---" (str/trim (first lines))))
      (when-let [end (first (keep-indexed (fn [idx line]
                                            (when (= "---" (str/trim line))
                                              (inc idx)))
                                          (rest lines)))]
        (try
          (let [block (str (str/join "\n" (cons "---" (subvec (vec lines) 1 end))) "\n")
                doc (yaml/parse-string block :keywords false)
                id (when (map? doc) (get doc "id"))]
            (when (and (string? id) (not (str/blank? id)))
              id))
          (catch Exception _ nil))))))

(defn derive-full-id
  "Derive canonical `<plan>/<slug>` ID from `rest-path` and optional explicit `node-id`."
  ([rest-path] (derive-full-id rest-path nil))
  ([rest-path node-id]
   (let [parts (str/split (str/replace (str rest-path) "\\" "/") #"/")
         stem (fs/strip-ext (fs/file-name rest-path))
         slug (or node-id (derive-node-slug rest-path stem))]
     (if (> (count parts) 1)
       (str (first parts) "/" slug)
       slug))))

(defn format-finding
  "Format a structured diagnostic map from `plans check --json` into a single line."
  [{:keys [where message]}]
  (if where
    (str where ": " message)
    message))

(defn parse-check-json
  "Parse `plans check --json` stdout into its vector of error finding maps."
  [stdout-text]
  (if (str/blank? stdout-text)
    []
    (try
      (let [parsed (json/parse-string stdout-text true)]
        (vec (or (:errors parsed) [])))
      (catch Exception _ []))))

(defn names-file
  "Whether a structured finding is about the node at `rest-path` (by exact `:where` or `:nodes` membership)."
  ([finding rest-path] (names-file finding rest-path nil))
  ([finding rest-path node-id]
   (let [full-id (derive-full-id rest-path node-id)]
     (or (= rest-path (:where finding))
         (boolean (some #(= full-id %) (:nodes finding)))))))

(defn choose
  "The findings to report: the written file's own, and the others not yet reported, if it has none."
  ([findings rest-path reported] (choose findings rest-path reported nil))
  ([findings rest-path reported node-id]
   (let [own (->> findings
                  (filter #(names-file % rest-path node-id))
                  (mapv format-finding))
         others (if (seq own)
                  []
                  (->> findings
                       (remove #(names-file % rest-path node-id))
                       (map format-finding)
                       (remove #(contains? reported %))
                       vec))]
     [own others])))

(defn remembered
  "What counts as reported after this write: only findings still standing, so one that returns is shown again."
  [findings reported shown]
  (let [standing (map format-finding findings)
        shown-set (set shown)]
    (set (filter #(or (contains? reported %) (contains? shown-set %)) standing))))

(defn message [folder rest-path own others]
  (when (or (seq own) (seq others))
    (str/join
     "\n"
     (concat
      [(str "Plans check (`" skill "`) after writing " folder "/" rest-path ", which the edit leaves inconsistent:")]
      (map #(str "- " %) own)
      (when (seq others) [(str "Elsewhere in " folder "/:")])
      (map #(str "- " %) others)
      ["The edit went ahead. Fix these, or carry on if later nodes will; once the graph is done, run `plans check`."]))))

(defn output [text]
  (when text
    {:hookSpecificOutput {:hookEventName "PostToolUse"
                          :additionalContext text}}))

;; The shell

(defn reported-path [session]
  (let [data (System/getenv "CLAUDE_PLUGIN_DATA")]
    (when (and (not (str/blank? data))
               (string? session)
               (re-matches session-id-re session))
      (fs/path data "plans-check" session))))

(defn read-reported [path]
  (if (and path (fs/regular-file? path))
    (try
      (->> (slurp (str path)) str/split-lines (remove str/blank?) set)
      (catch Exception _ #{}))
    #{}))

(defn write-reported [path reported]
  (when path
    (try
      (fs/create-dirs (fs/parent path))
      (spit (str path) (str/join "" (map #(str % "\n") (sort reported))))
      (catch Exception _ nil))))

(defn run-plans-check [plans-root]
  (let [plans-bin (let [env-bin (System/getenv "PLANS_BIN")]
                    (if (and env-bin (not (str/blank? env-bin)))
                      env-bin
                      "plans"))
        res (p/shell {:out :string :err :string :continue true}
                     plans-bin "check" "--plans" (str plans-root) "--json")]
    (if (= 1 (:exit res))
      (parse-check-json (:out res))
      [])))

(defn -main [& argv]
  (if (not= 3 (count argv))
    0
    (let [[root folder rest-path] argv]
      (if (non-node-path? rest-path)
        0
        (let [event (try
                      (let [raw (slurp *in*)]
                        (if (str/blank? raw) {} (json/parse-string raw)))
                      (catch Exception _ {}))
              store (reported-path (when (map? event) (get event "session_id")))
              plans-root (fs/path root folder)
              node-path (fs/path plans-root rest-path)]
          (try
            (let [findings (run-plans-check plans-root)
                  node-id (when (fs/regular-file? node-path)
                            (extract-explicit-id (slurp (str node-path))))
                  reported (read-reported store)
                  [own others] (choose findings rest-path reported node-id)
                  after (remembered findings reported (into own others))]
              (when (not= after reported)
                (write-reported store after))
              (when-let [result (output (message folder rest-path own others))]
                (println (json/generate-string result))))
            (catch Exception _ nil))
          0)))))

(when (= *file* (System/getProperty "babashka.file"))
  (System/exit (apply -main *command-line-args*)))
