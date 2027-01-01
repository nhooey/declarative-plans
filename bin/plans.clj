(ns plans
  "Check a project's declarative plan graph, list ready transitions, render status, and export graphs.

  Every plan lives in a domain-first nested tree under `plans/<plan>/` (or the
  configured plan root), with YAML frontmatter `state:` as the sole source of
  truth and inline Markdown sections separating state from transitions:

    ## Observed state   optional current-reality snapshot (anchored by `observed-commit`)
    ## Desired state    timeless checkable invariants (also serves as postconditions)
    ## Transition       idempotent reconciliation steps (omitted on pure goal nodes)

  Commands:
    [-C <dir>] check  [plan] [--plans <dir>] [--json] [--stale] [--strict]
    [-C <dir>] ready  [plan] [--plans <dir>] [--json]
    [-C <dir>] status [plan] [--open] [--stale] [--plans <dir>] [--json]
    [-C <dir>] graph  [plan] [--plans <dir>] [--format mermaid|dot] [--level plan|domain|leaf] [--direction TD|LR] [--open]
    hook              PostToolUse hook reading JSON from stdin

  Everything above `;; The shell` is pure: it takes values and returns new ones."
  (:require [babashka.cli :as cli]
            [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clj-yaml.core :as yaml]
            [clojure.data.xml :as xml]
            [clojure.string :as str]
            [loom.alg :as la]
            [loom.graph :as lg]
            [malli.core :as m]
            [malli.error :as me]
            [malli.transform :as mt])
  (:import [java.io ByteArrayOutputStream]
           [java.nio.charset StandardCharsets]
           [java.util Date Locale]))

(def open-states ["proposed" "approved" "in-progress"])
(def closed-states ["implemented" "dropped"])
(def open-state-set (set open-states))
(def closed-state-set (set closed-states))
(def all-states (into open-states closed-states))
(def link-keys ["needs" "superseded-by"])
(def recognized-sections #{"observed state" "desired state" "transition"})
(def reserved-data-dirs #{"_data" "data"})
(def overview-stems #{"_0-overview" "goal"})
(def decisions-file-re #"^_.*-decisions\.md$")
(def id-re #"^[a-z0-9][a-z0-9-]*$")
(def sha-re #"^[0-9a-fA-F]{7,40}$")
(def index-prefix-re #"^(\d+)\s+(.*)$")
(def default-plans-dir "plans")
(def hook-skill "software-design-declarative-plan-graph")
(def session-id-re #"^[A-Za-z0-9_-]{1,128}$")
(def preferences-relpath ".agents/skills/software-design-declarative-plan-graph.preferences.md")
(def plan-root-pref-re #"^[-*\s]*[Pp]lan root:\s*`?([^`\s]+)")
(def check-heading-re #"^###\s+check\b.*$")
(def non-goals-heading-re #"^#{2,6}\s+.*\bnon[- ]goals\b.*$")
(def non-goals-bold-re #"^(?:[-*+]\s+|\d+\.\s+)?\*\*non[- ]goals\b.*$")
(def hr-re #"^(?:---+|\*\*\*+|___+)$")
(def frontmatter-closing-fences #{"---" "..."})
(def external-uri-re #"^(?:[A-Za-z][A-Za-z0-9+.-]*:|//)")
(def source-line-anchor-re #"^L\d+(?:C\d+)?(?:-L\d+(?:C\d+)?)?$")
(def html-comment-re #"(?s)<!--.*?-->")
(def html-id-attr-re #"(?i)<[a-z][a-z0-9-]*\b[^>]*\bid\s*=\s*(?:\"([^\"]+)\"|'([^']+)'|([^\s\"'=<>`]+))")
(def html-anchor-name-re #"(?i)<a\b[^>]*\bname\s*=\s*(?:\"([^\"]+)\"|'([^']+)'|([^\s\"'=<>`]+))")
(def repo-qualified-path-re #"^([A-Za-z0-9][A-Za-z0-9._-]*)/([A-Za-z0-9._-]+):(.*)$")
(def bare-repo-ref-re #"^([A-Za-z0-9][A-Za-z0-9._-]*)/([A-Za-z0-9._-]+)$")
(def usage-line
  "usage: plans [-C <dir>] <check|ready|status|graph|hook> [plan] [--open] [--stale] [--strict] [--json] [--format mermaid|dot] [--level plan|domain|leaf] [--direction TD|LR] [--plans <dir>]")

(defn parse-plan-root-preference
  "Parse the last `Plan root:` entry from preferences Markdown text, normalizing leading `./` and trailing `/`."
  [text]
  (when (string? text)
    (reduce (fn [acc line]
              (if-let [[_ raw] (re-find plan-root-pref-re line)]
                (let [trimmed (-> raw
                                  (str/replace #"/+$" "")
                                  (str/replace #"^\./" ""))]
                  (if (str/blank? trimmed) acc trimmed))
                acc))
            nil
            (str/split-lines text))))

;; Validation helpers and closed 6-field Malli frontmatter schema

(defn non-blank-string? [v]
  (and (string? v) (not (str/blank? v))))

(defn coerce-yaml-scalar
  "Coerce a parsed YAML string or Date to a string (preserving ISO-8601 for parsed dates).
  Non-string values such as maps, vectors, booleans, and numbers are left uncoerced for schema validation."
  [v]
  (cond
    (string? v) v
    (instance? Date v) (.toString (.toInstant ^Date v))
    :else v))

(defn coerce-yaml-vector [v]
  (cond
    (sequential? v) (vec v)
    (nil? v) []
    :else v))

(def yaml-transformer
  (mt/transformer {:name :yaml}))

(def NonBlankString
  [:fn {:error/message "should be a non-blank string"
        :decode/yaml coerce-yaml-scalar}
   non-blank-string?])

(def NodeSlug
  [:and
   [:string {:decode/yaml coerce-yaml-scalar}]
   [:re {:error/message "must be lower-case letters, digits, and dashes"} id-re]])

(defn coerce-yaml-sha
  "Coerce a parsed YAML git SHA (string or all-digit integer) to a string."
  [v]
  (cond
    (string? v) v
    (integer? v) (str v)
    :else v))

(def GitCommitSha
  [:and
   [:string {:decode/yaml coerce-yaml-sha}]
   [:re {:error/message "must be a 7-40 character hexadecimal git commit SHA"} sha-re]])

(def StringList
  [:vector {:decode/yaml coerce-yaml-vector} NonBlankString])

(def frontmatter-schema
  [:and
   [:map {:closed true
          :decode/yaml (fn [x]
                         (if (map? x)
                           (into {} (map (fn [[k v]] [(str k) v])) x)
                           x))}
    ["state" (into [:enum {:error/message (str "must be one of " (str/join ", " all-states))
                           :decode/yaml coerce-yaml-scalar}]
                   all-states)]
    ["needs" {:optional true} StringList]
    ["touches" {:optional true} StringList]
    ["observed-commit" {:optional true} GitCommitSha]
    ["id" {:optional true} NodeSlug]
    ["superseded-by" {:optional true} NonBlankString]]
   [:fn {:error/message "`superseded-by` is only valid when `state` is `dropped`"}
    (fn [m]
      (or (= "dropped" (get m "state"))
          (not (contains? m "superseded-by"))))]])

(def compiled-frontmatter-schema
  (m/schema frontmatter-schema))

;; Diagnostics

(defn make-problem
  ([severity code message]
   {:severity severity :code code :message message})
  ([severity code message extra]
   (merge {:severity severity :code code :message message} extra)))

(defn format-problem
  "Format a structured problem map as a deterministic single-line string."
  [{:keys [where message]}]
  (if where
    (str where ": " message)
    message))

;; Parsing frontmatter and Markdown body

(defn derive-id
  "Derive a node slug from a filename stem: strip an optional leading `NN ` index and turn spaces to dashes."
  [stem]
  (let [base (if-let [[_ _ rest-name] (re-matches index-prefix-re stem)]
               rest-name
               stem)]
    (-> base str/trim (str/replace #"\s+" "-") str/lower-case)))

(defn readme-file?
  "Return true when `path` is a `README.md`/`readme.md` file (case-insensitive)."
  [path]
  (= "readme.md" (str/lower-case (fs/file-name path))))

(defn decisions-file?
  "Return true when `path` is a `_*-decisions.md` rationale file (case-insensitive)."
  [path]
  (boolean (re-matches decisions-file-re (str/lower-case (fs/file-name path)))))

(defn data-path?
  "Return true when `relpath` (relative to the plans root) has a `_data` or `data` directory segment inside a plan."
  [relpath]
  (let [parts (str/split (str/replace (str relpath) "\\" "/") #"/")]
    (when (> (count parts) 2)
      (boolean (some reserved-data-dirs (subvec parts 1 (dec (count parts))))))))

(defn overview-stem?
  "Return true when `stem` is a fractal overview/goal filename stem (`_0-overview` or `goal`, case-insensitive)."
  [stem]
  (contains? overview-stems (str/lower-case stem)))

(defn derive-node-slug
  "Derive a node slug from `relpath` (relative to the plans root) and `stem`.
  Overview/goal files (`_0-overview` or `goal`) derive `goal` at the plan root and `<dir-slugs>-goal` in subdirectories."
  [relpath stem]
  (if (overview-stem? stem)
    (let [parts (str/split (str/replace (str relpath) "\\" "/") #"/")
          parent-dirs (if (> (count parts) 2)
                        (subvec parts 1 (dec (count parts)))
                        [])]
      (if (empty? parent-dirs)
        "goal"
        (str (str/join "-" (map derive-id parent-dirs)) "-goal")))
    (derive-id stem)))

(defn full-id
  "Combine a plan name and node slug into a canonical plan-scoped ID."
  [plan slug]
  (str plan "/" slug))

(defn resolve-ref
  "Resolve a `needs` or `superseded-by` reference relative to `from-plan`."
  [from-plan ref]
  (if (str/includes? ref "/")
    ref
    (full-id from-plan ref)))

(defn format-ref
  "Format a canonical `plan/slug` ID relative to `from-plan` (short slug inside the same plan)."
  [from-plan id]
  (let [prefix (str from-plan "/")]
    (if (str/starts-with? id prefix)
      (subs id (count prefix))
      id)))

(defn split-frontmatter
  "Extract the YAML frontmatter block and remaining body text, returning [block body problems]."
  [text]
  (let [lines (str/split-lines (or text ""))]
    (if (or (empty? lines) (not= "---" (str/trim (first lines))))
      [nil text [(make-problem "error" "frontmatter" "no frontmatter: the file must open on a `---` line")]]
      (if-let [end (first (keep-indexed (fn [idx line]
                                          (when (= "---" (str/trim line))
                                            (inc idx)))
                                        (rest lines)))]
        (let [vlines (vec lines)
              block (str (str/join "\n" (cons "---" (subvec vlines 1 end))) "\n")
              body (str/join "\n" (subvec vlines (inc end)))]
          [block body []])
        [nil "" [(make-problem "error" "frontmatter" "frontmatter never closed with a `---` line")]]))))

(defn yaml-problem
  "Format a clj-yaml parse exception into a single-line problem string."
  [message]
  (let [lines (->> (str/split-lines (or message "yaml parse failed"))
                   (map str/trim)
                   (remove str/blank?))]
    (if-let [[_ line col] (some #(re-find #"line (\d+), column (\d+)" %) lines)]
      (str "frontmatter isn't YAML: line " line ", column " col ": " (first lines))
      (str "frontmatter isn't YAML: " (or (first lines) "parse error")))))

(defn parse-yaml-block
  "Parse a YAML frontmatter block, returning [document problems]."
  [block]
  (try
    [(yaml/parse-string block :keywords false) []]
    (catch Exception e
      [nil [(make-problem "error" "yaml" (yaml-problem (ex-message e)))]])))

(defn decode-frontmatter
  "Decode a parsed YAML document through `frontmatter-schema` via `malli.transform`."
  [document]
  (cond
    (nil? document) [{} []]
    (not (map? document)) [{} [(make-problem "error" "yaml" "frontmatter isn't `key: value` pairs")]]
    :else [(m/decode compiled-frontmatter-schema document yaml-transformer) []]))

(defn relpath-parts
  "Split a POSIX or OS-separated relative path string into non-empty path segments."
  [relpath]
  (str/split (str/replace (str relpath) "\\" "/") #"/"))

(defn rel-dir
  "Return the POSIX parent directory of `relpath`, or nil at top level."
  [relpath]
  (when-let [parent (fs/parent relpath)]
    (str/replace (str parent) "\\" "/")))

(defn parse-body
  "Extract the first `# H1` title, lower-cased `## H2` headings, and structural signals
  (`:lead-summary?`, `:has-check?`, `:has-non-goals?`), ignoring fenced code blocks."
  [body]
  (let [{:keys [title sections lead-summary? has-check? has-non-goals?]}
        (reduce (fn [{:keys [fence title seen-h2?] :as acc} line]
                  (let [trimmed (str/trim line)
                        lower (str/lower-case trimmed)]
                    (if-let [[_ ticks rest-line] (re-matches #"^(`{3,}|~{3,})(.*)$" trimmed)]
                      (let [fch (first ticks)
                            flen (count ticks)]
                        (cond
                          (nil? fence)
                          (if (and (= \` fch) (str/includes? rest-line "`"))
                            acc
                            (assoc acc :fence {:char fch :len flen}))

                          (and (= (:char fence) fch)
                               (>= flen (:len fence))
                               (str/blank? rest-line))
                          (assoc acc :fence nil)

                          :else acc))
                      (cond
                        fence
                        acc

                        (and (nil? title) (re-matches #"^#\s+(.+)$" trimmed))
                        (let [[_ t] (re-matches #"^#\s+(.+)$" trimmed)]
                          (assoc acc :title (str/trim t)))

                        (re-matches #"^##\s+(.+)$" trimmed)
                        (let [[_ h] (re-matches #"^##\s+(.+)$" trimmed)]
                          (cond-> (-> acc
                                      (assoc :seen-h2? true)
                                      (update :sections conj (str/lower-case (str/trim h))))
                            (re-matches non-goals-heading-re lower)
                            (assoc :has-non-goals? true)))

                        :else
                        (cond-> acc
                          (re-matches check-heading-re lower)
                          (assoc :has-check? true)

                          (or (re-matches non-goals-heading-re lower)
                              (re-matches non-goals-bold-re lower))
                          (assoc :has-non-goals? true)

                          (and title
                               (not seen-h2?)
                               (not (str/blank? trimmed))
                               (not (re-find #"^#{1,6}\s+" trimmed))
                               (not (re-matches hr-re trimmed)))
                          (assoc :lead-summary? true))))))
                {:fence nil
                 :title nil
                 :seen-h2? false
                 :lead-summary? false
                 :sections #{}
                 :has-check? false
                 :has-non-goals? false}
                (str/split-lines (or body "")))]
    {:title title
     :sections sections
     :lead-summary? lead-summary?
     :has-check? has-check?
     :has-non-goals? has-non-goals?}))

(defn node-state [node] (str (get-in node [:meta "state"] "")))
(defn open-node? [node] (contains? open-state-set (node-state node)))
(defn closed-node? [node] (contains? closed-state-set (node-state node)))
(defn done-node? [node] (= "implemented" (node-state node)))
(defn actionable-node? [node] (boolean (:has-transition? node)))
(defn plan-overview-node?
  "Return true when `node` is an L1 plan-root overview/goal file (`<plan>/_0-overview.md` or `<plan>/goal.md`)."
  [node]
  (and (boolean (:pure-goal-file? node))
       (= 2 (count (relpath-parts (:where node))))))

(defn node-title [node]
  (if (non-blank-string? (:title node))
    (:title node)
    (:slug node)))

(defn node-touches [node]
  (let [v (get-in node [:meta "touches"])]
    (if (sequential? v)
      (vec (filter non-blank-string? v))
      [])))

(defn reserved-doc-has-state?
  "Return true when raw Markdown `text` opens with YAML frontmatter containing a `state` key."
  [text]
  (let [[block _ fm-problems] (split-frontmatter text)]
    (when (and block (empty? fm-problems))
      (let [[doc yaml-problems] (parse-yaml-block block)]
        (and (empty? yaml-problems)
             (map? doc)
             (contains? doc "state"))))))

(defn build
  "Build `{full-id node}` graph and load-time structured problems from raw file records."
  [{:keys [files strays reserved-docs plan-dirs legacy-data-dirs]}]
  (let [parsed (mapv (fn [{:keys [plan relpath stem document body problems]}]
                       (let [[meta shape] (decode-frontmatter document)
                             all-probs (into (vec problems) shape)
                             explicit-id (get meta "id")
                             slug (if (non-blank-string? explicit-id)
                                    explicit-id
                                    (derive-node-slug relpath stem))
                             nid (full-id plan slug)
                             {:keys [title sections lead-summary? has-check? has-non-goals?]} (parse-body body)
                             node {:id nid
                                   :slug slug
                                   :plan plan
                                   :where relpath
                                   :stem stem
                                   :title title
                                   :sections sections
                                   :pure-goal-file? (overview-stem? stem)
                                   :lead-summary? lead-summary?
                                   :has-check? has-check?
                                   :has-non-goals? has-non-goals?
                                   :has-observed? (contains? sections "observed state")
                                   :has-desired? (contains? sections "desired state")
                                   :has-transition? (contains? sections "transition")
                                   :meta meta
                                   :parse-failed? (boolean (seq all-probs))}
                             tagged-probs (mapv #(assoc % :where relpath :plan plan :node nid) all-probs)]
                         [node tagged-probs]))
                     files)
        nodes (mapv first parsed)
        duplicates (->> (group-by :id nodes)
                        (sort-by key)
                        (mapcat (fn [[_ grp]]
                                  (let [ordered (sort-by :where grp)
                                        first-node (first ordered)]
                                    (map (fn [later]
                                           (make-problem
                                            "error"
                                            "duplicate-id"
                                            (str "id `" (:slug later) "` is also " (:where first-node))
                                            {:where (:where later)
                                             :plan (:plan later)
                                             :node (:id later)}))
                                         (rest ordered))))))
        file-problems (mapcat second parsed)
        stray-problems (map #(make-problem "error" "stray" "a node goes in a plan folder" {:where % :plan nil})
                            strays)
        reserved-doc-problems (keep (fn [{:keys [plan relpath text]}]
                                      (when (reserved-doc-has-state? text)
                                        (make-problem
                                         "error"
                                         "reserved-doc-frontmatter"
                                         "non-node document cannot declare frontmatter `state:`; move state to a plan node or remove the frontmatter"
                                         {:where relpath :plan plan})))
                                    reserved-docs)
        graph-map (into {}
                        (map (fn [[nid grp]]
                               [nid (first (sort-by :where grp))]))
                        (group-by :id nodes))
        all-plan-dirs (vec (sort (distinct (concat plan-dirs (map :plan nodes)))))]
    [(with-meta graph-map
       {::all-nodes (vec (sort-by :where nodes))
        ::plan-dirs all-plan-dirs
        ::reserved-docs (vec (or reserved-docs []))
        ::legacy-data-dirs (vec (sort-by :relpath (or legacy-data-dirs [])))})
     (vec (concat file-problems duplicates stray-problems reserved-doc-problems))]))

;; Checking (Malli schema + body + plan-scoped links + lifecycle + loom cycles + directories-first)

(defn raw-links
  "Return the raw vector of link targets for `k` on `node`."
  [node k]
  (let [v (get-in node [:meta k])]
    (cond
      (sequential? v) (vec (filter non-blank-string? v))
      (non-blank-string? v) [v]
      :else [])))

(defn resolved-links
  "Return the vector of canonical `plan/slug` targets for `k` on `node`."
  [node k]
  (mapv #(resolve-ref (:plan node) %) (raw-links node k)))

(defn format-malli-errors
  "Convert a Malli explanation for `node` into deterministic structured problem maps."
  [node explanation]
  (let [ctx {:where (:where node) :plan (:plan node) :node (:id node)}
        humanized (me/humanize explanation)]
    (cond
      (map? humanized)
      (let [top-errors (get humanized :malli/error)
            field-errors (->> (dissoc humanized :malli/error)
                              (sort-by (comp str key))
                              (map (fn [[k v]]
                                     (let [msgs (if (sequential? v)
                                                  (remove nil? (flatten v))
                                                  [v])]
                                       (make-problem "error" "schema"
                                                     (str "`" k "`: " (str/join "; " msgs))
                                                     ctx)))))]
        (vec (concat field-errors
                     (map #(make-problem "error" "schema" (str %) ctx) top-errors))))

      (sequential? humanized)
      (mapv #(make-problem "error" "schema" (str %) ctx) humanized)

      :else
      [(make-problem "error" "schema" (str humanized) ctx)])))

(defn schema-problems [node]
  (if (:parse-failed? node)
    []
    (if-let [explanation (m/explain compiled-frontmatter-schema (:meta node))]
      (format-malli-errors node explanation)
      [])))

(defn body-problems [node]
  (if (:parse-failed? node)
    []
    (let [ctx {:where (:where node) :plan (:plan node) :node (:id node)}]
      (cond-> []
        (not (non-blank-string? (:title node)))
        (conj (make-problem "error" "missing-title" "missing `# Title` heading" ctx))

        (and (:pure-goal-file? node) (:has-transition? node))
        (conj (make-problem "error" "goal-has-transition"
                            "overview/goal node must not contain `## Transition`"
                            ctx))

        (and (:pure-goal-file? node) (not (:has-desired? node)))
        (conj (make-problem "error" "goal-missing-desired"
                            "overview/goal node must contain `## Desired state`"
                            ctx))

        (and (not (:pure-goal-file? node))
             (not-any? recognized-sections (:sections node)))
        (conj (make-problem "error" "missing-section"
                            "must contain at least one of `## Observed state`, `## Desired state`, or `## Transition`"
                            ctx))))))

(defn link-problems [node graph]
  (let [ctx {:where (:where node) :plan (:plan node) :node (:id node)}]
    (vec
     (for [k link-keys
           raw-ref (raw-links node k)
           :let [target (resolve-ref (:plan node) raw-ref)]
           :when (or (not (contains? graph target)) (= target (:id node)))]
       (if (not (contains? graph target))
         (make-problem "error" "missing-link"
                       (str "`" k "` names `" raw-ref "`, which has no node")
                       ctx)
         (make-problem "error" "self-link"
                       (str "`" k "` names the node itself")
                       ctx))))))

(defn lifecycle-problems [node graph]
  (let [ctx {:where (:where node) :plan (:plan node) :node (:id node)}
        st (node-state node)]
    (vec
     (for [raw-ref (raw-links node "needs")
           :let [target-id (resolve-ref (:plan node) raw-ref)
                 target (get graph target-id)]
           :when target
           :let [ts (node-state target)]
           :when (or (and (= "implemented" st) (not= "implemented" ts))
                     (and (open-node? node) (= "dropped" ts)))]
       (if (= "implemented" st)
         (make-problem "error" "lifecycle"
                       (str "`implemented` node cannot need `" raw-ref "` (state: `" ts "`)")
                       ctx)
         (make-problem "error" "lifecycle"
                       (str "open node (`" st "`) cannot need dropped node `" raw-ref "`")
                       ctx))))))

(defn node-problems [node graph]
  (let [ctx {:where (:where node) :plan (:plan node) :node (:id node)}]
    (vec
     (concat
      (when-not (re-matches id-re (:slug node))
        [(make-problem "error" "id-format"
                       (str "id `" (:slug node) "` must be lower-case letters, digits, and dashes")
                       ctx)])
      (schema-problems node)
      (body-problems node)
      (link-problems node graph)
      (lifecycle-problems node graph)))))

(defn dep-graph
  "Build a `loom.graph/digraph` where `node-id -> target-id` represents `needs`."
  [graph]
  (let [node-ids (sort (keys graph))
        all-nodes (or (::all-nodes (meta graph)) (vals graph))
        edges (for [node all-nodes
                    :let [node-id (:id node)]
                    target-id (resolved-links node "needs")
                    :when (and (contains? graph target-id) (not= node-id target-id))]
                [node-id target-id])]
    (apply lg/digraph (concat node-ids edges))))

(defn cycle-problems
  "Return cycle problem maps for `needs` using `loom.alg/scc` and `loom.alg/bf-path`."
  ([graph] (cycle-problems graph nil))
  ([graph plan-filter]
   (let [dg (dep-graph graph)]
     (if (la/dag? dg)
       []
       (->> (la/scc dg)
            (filter #(> (count %) 1))
            (map sort)
            (sort-by first)
            (filter (fn [comp-nodes]
                      (or (nil? plan-filter)
                          (some #(= plan-filter (:plan (get graph %))) comp-nodes))))
            (mapv (fn [comp-nodes]
                    (let [comp-set (set comp-nodes)
                          start (first comp-nodes)
                          nxt (first (sort (filter comp-set (lg/successors dg start))))
                          path (vec (cons start (la/bf-path dg nxt start)))
                          plans-in-cycle (set (map #(:plan (get graph %)) path))
                          single-plan (when (= 1 (count plans-in-cycle)) (first plans-in-cycle))
                          display-path (if single-plan
                                         (map #(format-ref single-plan %) path)
                                         path)]
                      (make-problem "error" "cycle"
                                    (str "`needs` cycle: " (str/join " → " display-path))
                                    {:nodes (vec (distinct path))
                                     :plan single-plan})))))))))

(defn transitive-needs
  "Return the set of all direct and transitive `needs` canonical IDs for `node-id`."
  [graph node-id]
  (disj (set (la/bf-traverse (dep-graph graph) node-id)) node-id))

(defn transitive-dependents
  "Return the set of all nodes that directly or transitively depend on `node-id` via `needs`."
  [graph node-id]
  (disj (set (la/bf-traverse (lg/transpose (dep-graph graph)) node-id)) node-id))

(defn topo-sort-nodes
  "Return canonical node IDs in topological order along `needs`."
  [graph]
  (let [dg (dep-graph graph)]
    (vec (or (la/topsort (lg/transpose dg))
             (sort (keys graph))))))

(defn index-of
  "Return the parsed leading numeric index of `name`, or nil."
  [name]
  (when-let [[_ num _] (re-matches index-prefix-re name)]
    (bigint num)))

(defn ancestor-dirs
  "Return directory entry records for each nested directory ancestor of `relpath`."
  [relpath]
  (->> (iterate fs/parent (fs/parent relpath))
       (take-while #(and % (fs/parent %)))
       (map (fn [d]
              {:parent (str (fs/parent d))
               :name (fs/file-name d)
               :kind :dir
               :where (str d)}))))

(defn index-order-problems
  "Flag numbered files sitting beside numbered sibling directories in the same parent directory."
  [nodes]
  (let [entries (for [n nodes
                      :let [w (:where n)]
                      item (cons {:parent (str (fs/parent w))
                                  :name (fs/file-name w)
                                  :kind :file
                                  :where w
                                  :plan (:plan n)
                                  :node (:id n)}
                                 (ancestor-dirs w))]
                  item)]
    (vec
     (for [[_parent grp] (sort-by key (group-by :parent entries))
           :let [dirs (->> grp
                           (filter #(= :dir (:kind %)))
                           (map (juxt :name #(index-of (:name %))))
                           (filter second)
                           distinct
                           (sort-by second))
                 files (->> grp
                            (filter #(= :file (:kind %)))
                            (sort-by :where))]
           :when (seq dirs)
           :let [[first-dir-name _] (first dirs)]
           f files
           :let [fidx (index-of (:name f))]
           :when fidx]
       (make-problem
        "error"
        "index-order"
        (str "numbered file `" (:name f) "` sits beside numbered sibling directory `"
             first-dir-name "/`; put it in a numbered directory so directories-first viewers keep the index order")
        {:where (:where f)
         :plan (:plan f)
         :node (:node f)})))))

(defn select-nodes
  "Return nodes matching `plan-filter`, or all nodes when `plan-filter` is nil."
  [graph plan-filter]
  (let [all-nodes (sort-by :where (or (::all-nodes (meta graph)) (vals graph)))]
    (if plan-filter
      (filterv #(= plan-filter (:plan %)) all-nodes)
      (vec all-nodes))))

(defn check
  "Check node schemas, body structure, plan-scoped links, lifecycle invariants, directories-first order, and cycles."
  ([graph] (check graph nil))
  ([graph plan-filter]
   (let [nodes (select-nodes graph plan-filter)
         node-probs (mapcat #(node-problems % graph) nodes)
         order-probs (index-order-problems nodes)
         cycle-probs (cycle-problems graph plan-filter)]
     (vec (concat node-probs order-probs cycle-probs)))))

;; Warning-level structural lints (`plans check` warnings / `--strict`)

(defn missing-overview-warnings
  "Warn when a plan directory has no plan-root overview node (`_0-overview.md`)."
  [graph plan-filter]
  (let [all-nodes (or (::all-nodes (meta graph)) (vals graph))
        by-plan (group-by :plan all-nodes)
        all-plan-dirs (or (::plan-dirs (meta graph)) (sort (keys by-plan)))
        selected-plans (if plan-filter
                         (filter #(= plan-filter %) all-plan-dirs)
                         all-plan-dirs)]
    (vec
     (for [p selected-plans
           :when (not-any? plan-overview-node? (get by-plan p))]
       (make-problem "warning" "missing-overview"
                     "plan directory has no `_0-overview.md`"
                     {:where (str p "/") :plan p})))))

(defn overview-structure-warnings
  "Warn on overview nodes missing lead summary (L1), `### Check` (L1/L2+), or `Non-Goals` (L1)."
  [nodes]
  (vec
   (mapcat
    (fn [n]
      (if (and (:pure-goal-file? n) (not (:parse-failed? n)))
        (let [ctx {:where (:where n) :plan (:plan n) :node (:id n)}
              l1? (plan-overview-node? n)]
          (cond-> []
            (and l1? (non-blank-string? (:title n)) (not (:lead-summary? n)))
            (conj (make-problem "warning" "missing-lead-summary"
                                "plan `_0-overview.md` has no summary text between `# Title` and the first `##` heading"
                                ctx))

            (not (:has-check? n))
            (conj (make-problem "warning" "missing-check"
                                "overview node lacks a `### Check` heading"
                                ctx))

            (and l1? (not (:has-non-goals? n)))
            (conj (make-problem "warning" "missing-non-goals"
                                "plan `_0-overview.md` lacks a `Non-Goals` heading or bold lead-in"
                                ctx))))
        []))
    nodes)))

(defn unwired-children-warnings
  "Warn when an `approved` or `in-progress` overview node has non-dropped child nodes in its subtree
  not transitively reachable from its `needs:`."
  [graph nodes]
  (let [dg (dep-graph graph)
        all-graph-nodes (vec (vals graph))]
    (vec
     (keep
      (fn [ov]
        (when (and (:pure-goal-file? ov)
                   (not (:parse-failed? ov))
                   (contains? #{"approved" "in-progress"} (node-state ov)))
          (let [ov-dir (rel-dir (:where ov))
                dir-prefix (str ov-dir "/")
                children (filter #(and (not= (:id %) (:id ov))
                                       (not= "dropped" (node-state %))
                                       (str/starts-with? (:where %) dir-prefix))
                                 all-graph-nodes)
                reachable (disj (set (la/bf-traverse dg (:id ov))) (:id ov))
                unwired (->> children
                             (remove #(contains? reachable (:id %)))
                             (sort-by :id)
                             vec)]
            (when (seq unwired)
              (make-problem "warning" "unwired-children"
                            (str "overview has child node(s) not transitively reachable from `needs`: "
                                 (str/join ", " (map #(format-ref (:plan ov) (:id %)) unwired)))
                            {:where (:where ov)
                             :plan (:plan ov)
                             :node (:id ov)
                             :unwired (mapv :id unwired)})))))
      nodes))))

(defn closeable-goal-warnings
  "Warn when an `approved` pure-goal node has non-empty `needs` that are all in `implemented` state."
  [graph nodes]
  (vec
   (keep
    (fn [n]
      (let [deps (resolved-links n "needs")]
        (when (and (not (:parse-failed? n))
                   (not (actionable-node? n))
                   (= "approved" (node-state n))
                   (seq deps)
                   (every? #(and (contains? graph %)
                                 (done-node? (get graph %)))
                           deps))
          (make-problem "warning" "closeable-goal"
                        "approved pure-goal node has all `needs` implemented; verify `## Desired state` and mark `implemented`"
                        {:where (:where n) :plan (:plan n) :node (:id n)}))))
    nodes)))

(defn legacy-alias-warnings
  "Warn when deprecated legacy filenames (`goal.md`, `_2-decisions.md`, `data/`) are encountered."
  [graph nodes plan-filter]
  (let [goal-warnings
        (for [n nodes
              :when (and (:pure-goal-file? n)
                         (not= "_0-overview" (str/lower-case (or (:stem n) ""))))]
          (make-problem "warning" "legacy-alias"
                        (str "legacy filename `" (fs/file-name (:where n)) "`; rename to `_0-overview.md`")
                        {:where (:where n) :plan (:plan n) :node (:id n)}))
        decisions-warnings
        (for [{:keys [plan relpath]} (sort-by :relpath (::reserved-docs (meta graph)))
              :when (and (or (nil? plan-filter) (= plan-filter plan))
                         (decisions-file? relpath)
                         (not= "_1-decisions.md" (str/lower-case (fs/file-name relpath))))]
          (make-problem "warning" "legacy-alias"
                        (str "legacy filename `" (fs/file-name relpath) "`; rename to `_1-decisions.md`")
                        {:where relpath :plan plan}))
        data-warnings
        (for [{:keys [plan relpath]} (sort-by :relpath (::legacy-data-dirs (meta graph)))
              :when (or (nil? plan-filter) (= plan-filter plan))]
          (make-problem "warning" "legacy-alias"
                        "legacy directory `data/`; rename to `_data/`"
                        {:where relpath :plan plan}))]
    (vec (concat goal-warnings decisions-warnings data-warnings))))

(defn check-warnings
  "Return non-breaking warning-level structural lint diagnostics for `graph`."
  ([graph] (check-warnings graph nil))
  ([graph plan-filter]
   (let [nodes (select-nodes graph plan-filter)]
     (vec (concat (missing-overview-warnings graph plan-filter)
                  (overview-structure-warnings nodes)
                  (unwired-children-warnings graph nodes)
                  (closeable-goal-warnings graph nodes)
                  (legacy-alias-warnings graph nodes plan-filter))))))

;; Pure Markdown link and GFM `#heading-slug` validation (`plans check` only)

(defn blank-frontmatter
  "Replace leading YAML frontmatter lines (`--- ... ---` or `--- ... ...`) with empty lines
  so `cmark-gfm --sourcepos` preserves exact 1-based line numbers."
  [text]
  (let [s (or text "")
        lines (vec (str/split s #"\r?\n" -1))]
    (if (and (seq lines) (= "---" (str/trim (first lines))))
      (if-let [end (first (keep-indexed (fn [idx line]
                                          (when (contains? frontmatter-closing-fences (str/trim line))
                                            (inc idx)))
                                        (rest lines)))]
        (str/join "\n" (concat (repeat (inc end) "") (subvec lines (inc end))))
        s)
      s)))

(defn- hex-digit-val [ch]
  (let [n (int ch)]
    (cond
      (<= (int \0) n (int \9)) (- n (int \0))
      (<= (int \a) n (int \f)) (+ 10 (- n (int \a)))
      (<= (int \A) n (int \F)) (+ 10 (- n (int \A)))
      :else nil)))

(defn decode-percent-uri
  "Decode RFC 3986 `%HH` UTF-8 escape sequences in `s` while preserving literal `+`.
  Returns `{:ok decoded}` or `{:error \"malformed percent-encoding\"}`."
  [s]
  (let [s (str s)
        len (count s)
        out (StringBuilder.)
        buf (ByteArrayOutputStream.)
        flush-buf! (fn []
                     (when (pos? (.size buf))
                       (.append out (String. (.toByteArray buf) StandardCharsets/UTF_8))
                       (.reset buf)))]
    (loop [i 0]
      (if (>= i len)
        (do (flush-buf!)
            {:ok (str out)})
        (let [ch (.charAt ^String s i)]
          (if (= \% ch)
            (if (>= (+ i 2) len)
              {:error "malformed percent-encoding"}
              (let [hi (hex-digit-val (.charAt ^String s (+ i 1)))
                    lo (hex-digit-val (.charAt ^String s (+ i 2)))]
                (if (and hi lo)
                  (do (.write buf (int (+ (* 16 hi) lo)))
                      (recur (+ i 3)))
                  {:error "malformed percent-encoding"})))
            (do (flush-buf!)
                (.append out ch)
                (recur (inc i)))))))))

(defn- slug-keep-codepoint? [^long cp]
  (let [icp (int cp)]
    (or (= icp (int \-))
        (= icp (int \_))
        (Character/isLetterOrDigit icp)
        (let [t (Character/getType icp)]
          (or (= t Character/NON_SPACING_MARK)
              (= t Character/COMBINING_SPACING_MARK)
              (= t Character/ENCLOSING_MARK)
              (= t Character/LETTER_NUMBER)
              (= t Character/OTHER_NUMBER))))))

(defn gfm-heading-slug
  "Compute the base GitHub Flavored Markdown (`github-slugger`) anchor slug for plain heading `text`.
  Preserves letters, numbers, combining marks, `-`, and `_`, turning ASCII spaces into `-` without
  collapsing spaces left by stripped punctuation."
  [text]
  (let [lower (.toLowerCase (str/trim (str text)) Locale/ROOT)
        len (.length lower)
        sb (StringBuilder.)]
    (loop [i 0]
      (if (>= i len)
        (str sb)
        (let [cp (.codePointAt lower i)
              step (Character/charCount cp)]
          (cond
            (= cp (int \space)) (.append sb \-)
            (slug-keep-codepoint? cp) (.appendCodePoint sb cp))
          (recur (+ i step)))))))

(defn- xml-tag-name [node]
  (when (xml/element? node)
    (name (:tag node))))

(defn- xml-start-line [node]
  (when-let [sp (get-in node [:attrs :sourcepos])]
    (when-let [[_ line] (re-find #"^(\d+):" sp)]
      (parse-long line))))

(defn- xml-heading-text
  "Recursively extract inline plain text from a `cmark-gfm` XML heading element, ignoring `<html_inline>`
  and XML pretty-print indentation between child elements."
  [node]
  (when (xml/element? node)
    (case (xml-tag-name node)
      ("text" "code") (apply str (:content node))
      "html_inline" ""
      ("softbreak" "linebreak") " "
      (apply str (map xml-heading-text (:content node))))))

(defn- extract-html-anchors
  "Extract explicit `id` attributes and `<a name=...>` attributes from raw HTML text, ignoring comments."
  [html-text]
  (let [cleaned (str/replace (str html-text) html-comment-re "")
        pick (fn [[_ dq sq uq]] (or dq sq uq))]
    (concat (keep pick (re-seq html-id-attr-re cleaned))
            (keep pick (re-seq html-anchor-name-re cleaned)))))

(defn extract-doc-anchors
  "Return the set of valid GFM heading slugs (with `github-slugger` `-1`/`-2` deduplication)
  and explicit HTML anchor IDs from a parsed `cmark-gfm` XML document."
  [doc]
  (if-not doc
    #{}
    (let [events (letfn [(walk [node]
                           (when (xml/element? node)
                             (case (xml-tag-name node)
                               "heading"
                               (concat [{:kind :heading :text (xml-heading-text node)}]
                                       (mapcat walk (:content node)))

                               ("html_inline" "html_block")
                               (map (fn [a] {:kind :html-anchor :anchor a})
                                    (extract-html-anchors (apply str (:content node))))

                               (mapcat walk (:content node)))))]
                   (walk doc))
          {:keys [used]}
          (reduce (fn [{:keys [used counts] :as acc} {:keys [kind text anchor]}]
                    (case kind
                      :html-anchor
                      (if (non-blank-string? anchor)
                        (update acc :used conj anchor)
                        acc)

                      :heading
                      (let [base (gfm-heading-slug text)]
                        (cond
                          (str/blank? base)
                          acc

                          (not (contains? used base))
                          {:used (conj used base)
                           :counts (assoc counts base (get counts base 0))}

                          :else
                          (loop [n (inc (get counts base 0))]
                            (let [cand (str base "-" n)]
                              (if (contains? used cand)
                                (recur (inc n))
                                {:used (conj used cand)
                                 :counts (assoc counts base n)})))))))
                  {:used #{} :counts {}}
                  events)]
      used)))

(defn split-link-destination
  "Split a non-external Markdown link destination into `{:destination raw :raw-path ... :raw-fragment ...}`,
  stripping optional `?query` before `#fragment`. Returns nil for external schemes (`http:`, `mailto:`, `//`, etc.)."
  [raw-dest]
  (when (string? raw-dest)
    (let [dest (str/trim raw-dest)]
      (when (and (not (str/blank? dest))
                 (not (re-find external-uri-re dest)))
        (let [hash-idx (str/index-of dest "#")
              before-hash (if hash-idx (subs dest 0 hash-idx) dest)
              raw-frag (when hash-idx (subs dest (inc hash-idx)))
              q-idx (str/index-of before-hash "?")
              raw-path (if q-idx (subs before-hash 0 q-idx) before-hash)]
          {:destination dest
           :raw-path raw-path
           :raw-fragment (when (and raw-frag (not (str/blank? raw-frag))) raw-frag)})))))

(defn extract-doc-links
  "Extract relative `<link>` and `<image>` references from a parsed `cmark-gfm` XML document,
  preserving 1-based `:line` from `sourcepos`."
  [doc]
  (if-not doc
    []
    (letfn [(walk [node inherited-line]
              (when (xml/element? node)
                (let [line (or (xml-start-line node) inherited-line)
                      tag (xml-tag-name node)
                      here (when (or (= "link" tag) (= "image" tag))
                             (when-let [parts (split-link-destination (get-in node [:attrs :destination]))]
                               [(assoc parts :line (or line 1))]))]
                  (concat here (mapcat #(walk % line) (:content node))))))]
      (vec (walk doc 1)))))

(defn markdown-link-warnings
  "Validate relative Markdown links and `#heading-slug` anchors purely against pre-resolved target facts."
  [{:keys [sources targets]}]
  (vec
   (for [{:keys [where plan node anchors links]} (sort-by :where sources)
         :let [base-ctx (cond-> {:where where :plan plan}
                          node (assoc :node node))]
         {:keys [destination raw-path raw-fragment line target-key]} links
         :let [ctx (assoc base-ctx :line line)
               path-res (decode-percent-uri (or raw-path ""))
               frag-res (when raw-fragment (decode-percent-uri raw-fragment))]
         problem
         (cond
           (:error path-res)
           [(make-problem "warning" "broken-link"
                          (str "line " line ": broken relative link `" destination "` (" (:error path-res) ")")
                          ctx)]

           (str/blank? (:ok path-res))
           (cond
             (nil? raw-fragment)
             []

             (:error frag-res)
             [(make-problem "warning" "broken-anchor"
                            (str "line " line ": broken heading anchor `#" raw-fragment "` in `" where "` (" (:error frag-res) ")")
                            ctx)]

             (not (contains? anchors (:ok frag-res)))
             [(make-problem "warning" "broken-anchor"
                            (str "line " line ": broken heading anchor `#" (:ok frag-res) "` in `" where "`")
                            ctx)]

             :else [])

           :else
           (let [{:keys [exists? directory? markdown? display-target has-readme? readme-display readme-anchors]
                  target-anchors :anchors} (get targets target-key)
                 disp (or display-target (:ok path-res))]
             (cond
               (not exists?)
               [(make-problem "warning" "broken-link"
                              (str "line " line ": broken relative link `" destination "` (target `" disp "` does not exist)")
                              ctx)]

               (nil? raw-fragment)
               []

               (:error frag-res)
               [(make-problem "warning" "broken-anchor"
                              (str "line " line ": broken heading anchor `#" raw-fragment "` in `" disp "` (" (:error frag-res) ")")
                              ctx)]

               markdown?
               (if (contains? target-anchors (:ok frag-res))
                 []
                 [(make-problem "warning" "broken-anchor"
                                (str "line " line ": broken heading anchor `#" (:ok frag-res) "` in `" disp "`")
                                ctx)])

               directory?
               (if has-readme?
                 (if (contains? readme-anchors (:ok frag-res))
                   []
                   [(make-problem "warning" "broken-anchor"
                                  (str "line " line ": broken heading anchor `#" (:ok frag-res) "` in `" (or readme-display disp) "`")
                                  ctx)])
                 [(make-problem "warning" "broken-anchor"
                                (str "line " line ": broken anchor `#" (:ok frag-res) "` on non-Markdown target `" disp "`")
                                ctx)])

               :else
               (if (re-matches source-line-anchor-re (:ok frag-res))
                 []
                 [(make-problem "warning" "broken-anchor"
                                (str "line " line ": broken anchor `#" (:ok frag-res) "` on non-Markdown target `" disp "`")
                                ctx)]))))]
     problem)))

;; Touches overlap detection and parallel wave planning (`plans ready`)

(defn normalize-touch [s]
  (let [trimmed (str/trim (str s))]
    (if (and (> (count trimmed) 1) (str/ends-with? trimmed "/"))
      (subs trimmed 0 (dec (count trimmed)))
      trimmed)))

(defn parse-repo-qualified-touch
  "Parse explicit `<owner>/<repo>:<path>` touch syntax into `{:repo \"owner/repo\" :path \"...\"}`, or nil.
  Excludes `.` and `..` as repo segments so relative paths are never misclassified."
  [s]
  (let [trimmed (str/trim (str s))]
    (when-let [[_ owner repo rel] (re-matches repo-qualified-path-re trimmed)]
      (when-not (contains? #{"." ".."} repo)
        {:repo (str owner "/" repo)
         :path (normalize-touch rel)}))))

(defn repo-qualified-path?
  "Return true when `s` uses explicit `<owner>/<repo>:<path>` syntax."
  [s]
  (boolean (parse-repo-qualified-touch s)))

(defn bare-repo-ref?
  "Return true when `s` syntactically matches bare `<owner>/<repo>` (two segments, no `:`, no `*`, no trailing `/`)."
  [s]
  (let [trimmed (str/trim (str s))]
    (boolean
     (when-let [[_ _ repo] (re-matches bare-repo-ref-re trimmed)]
       (not (contains? #{"." ".."} repo))))))

(defn glob-prefix [s]
  (let [idx (str/index-of s "*")]
    (if idx
      (let [before (subs s 0 idx)]
        (normalize-touch before))
      nil)))

(defn path-prefix-match? [a b]
  (or (= a b)
      (str/starts-with? a (str b "/"))
      (str/starts-with? b (str a "/"))))

(defn raw-path-overlap? [a b]
  (let [ga (glob-prefix a)
        gb (glob-prefix b)]
    (cond
      (or (str/blank? a) (str/blank? b)) false
      (= a b) true
      (and (nil? ga) (nil? gb)) (path-prefix-match? a b)
      (and ga (nil? gb)) (or (str/blank? ga) (path-prefix-match? ga b))
      (and (nil? ga) gb) (or (str/blank? gb) (path-prefix-match? a gb))
      :else (or (str/blank? ga) (str/blank? gb) (path-prefix-match? ga gb)))))

(defn touches-overlap?
  "Return true when two `touches` patterns/paths could modify overlapping files or repositories.
  Handles local paths, globs, `<owner>/<repo>`, and `<owner>/<repo>:<path>` entries."
  [raw-a raw-b]
  (let [a (normalize-touch raw-a)
        b (normalize-touch raw-b)
        qa (parse-repo-qualified-touch a)
        qb (parse-repo-qualified-touch b)]
    (cond
      (or (str/blank? a) (str/blank? b)) false
      (and qa qb)
      (and (= (:repo qa) (:repo qb))
           (or (str/blank? (:path qa))
               (str/blank? (:path qb))
               (raw-path-overlap? (:path qa) (:path qb))))
      qa (= (:repo qa) b)
      qb (= a (:repo qb))
      :else (raw-path-overlap? a b))))

(defn overlapping-touches
  "Return pairs `[ta tb]` of colliding `touches` entries between nodes `n1` and `n2`."
  [n1 n2]
  (vec
   (for [a (node-touches n1)
         b (node-touches n2)
         :when (touches-overlap? a b)]
     [a b])))

(defn nodes-collide? [n1 n2]
  (boolean (seq (overlapping-touches n1 n2))))

(defn waiting-on [node graph]
  (vec (for [target-id (resolved-links node "needs")
             :when (and (contains? graph target-id)
                        (not= "implemented" (node-state (get graph target-id))))]
         target-id)))

(defn closeable-goal?
  "Return true when `node` is an `approved` pure-goal node (no `## Transition`) whose `needs` are all `implemented`."
  [node graph]
  (and (not (actionable-node? node))
       (= "approved" (node-state node))
       (empty? (waiting-on node graph))))

(defn ready-nodes
  "Return actionable (`## Transition`) nodes in `state: approved` whose `needs` are all `implemented`."
  ([graph] (ready-nodes graph nil))
  ([graph plan-filter]
   (->> (select-nodes graph plan-filter)
        (filter #(and (actionable-node? %)
                      (= "approved" (node-state %))
                      (empty? (waiting-on % graph))))
        (sort-by :id)
        vec)))

(defn closeable-goals
  "Return pure-goal nodes in `state: approved` whose `needs` are all `implemented`."
  ([graph] (closeable-goals graph nil))
  ([graph plan-filter]
   (->> (select-nodes graph plan-filter)
        (filter #(closeable-goal? % graph))
        (sort-by :id)
        vec)))

(defn plan-ready-waves
  "Check ready nodes against `in-progress` nodes, partition non-colliding ready nodes into parallel waves,
  and collect ready-to-close pure-goal nodes."
  ([graph] (plan-ready-waves graph nil))
  ([graph plan-filter]
   (let [candidates (ready-nodes graph plan-filter)
         goals (closeable-goals graph plan-filter)
         in-progress (->> (vals graph)
                          (filter #(= "in-progress" (node-state %)))
                          (sort-by :id)
                          vec)
         {:keys [clear conflicts]}
         (reduce (fn [acc node]
                   (let [hits (vec (keep (fn [ip]
                                           (when-let [ov (seq (overlapping-touches node ip))]
                                             {:node ip :touches (vec (distinct (map first ov)))}))
                                         in-progress))]
                     (if (seq hits)
                       (update acc :conflicts conj {:node node :in-progress hits})
                       (update acc :clear conj node))))
                 {:clear [] :conflicts []}
                 candidates)
         waves (loop [remaining clear
                      acc []]
                 (if (empty? remaining)
                   acc
                   (let [[wave deferred]
                         (reduce (fn [[w d] node]
                                   (if (some #(nodes-collide? node %) w)
                                     [w (conj d node)]
                                     [(conj w node) d]))
                                 [[] []]
                                 remaining)]
                     (recur deferred (conj acc wave)))))]
     {:waves waves
      :conflicts conflicts
      :closeable-goals goals})))

(defn display-id
  "Format node ID for CLI output: short slug when `plan-filter` is set, canonical `plan/slug` otherwise."
  [node plan-filter]
  (if plan-filter (:slug node) (:id node)))

(defn ready-json-data [graph plan-filter]
  (let [{:keys [waves conflicts closeable-goals]} (plan-ready-waves graph plan-filter)
        node->map (fn [n]
                    {:id (:id n)
                     :slug (:slug n)
                     :plan (:plan n)
                     :title (node-title n)
                     :where (:where n)
                     :touches (node-touches n)})]
    {:waves (mapv #(mapv node->map %) waves)
     :conflicts (mapv (fn [{:keys [node in-progress]}]
                        (assoc (node->map node)
                               :in_progress (mapv (fn [{ip :node :keys [touches]}]
                                                    {:id (:id ip)
                                                     :title (node-title ip)
                                                     :touches touches})
                                                  in-progress)))
                      conflicts)
     :closeable-goals (mapv node->map closeable-goals)}))

(defn format-ready-report [graph plan-filter]
  (let [{:keys [waves conflicts closeable-goals]} (plan-ready-waves graph plan-filter)]
    (if (and (empty? waves) (empty? conflicts) (empty? closeable-goals))
      "No ready transitions.\n"
      (let [wave-blocks
            (map-indexed
             (fn [idx wave]
               (str "Wave " (inc idx) " (parallel):\n"
                    (str/join "\n"
                              (map (fn [n]
                                     (str "  " (display-id n plan-filter) " — " (node-title n)))
                                   wave))))
             waves)
            conflict-block
            (when (seq conflicts)
              (str "Conflicting with in-progress:\n"
                   (str/join "\n"
                             (map (fn [{:keys [node in-progress]}]
                                    (let [details (str/join ", "
                                                            (map (fn [{ip :node :keys [touches]}]
                                                                   (str (display-id ip plan-filter)
                                                                        " on " (str/join ", " touches)))
                                                                 in-progress))]
                                      (str "  " (display-id node plan-filter) " — " (node-title node)
                                           " (conflicts with: " details ")")))
                                  conflicts))))
            closeable-block
            (when (seq closeable-goals)
              (str "Ready to close (goals):\n"
                   (str/join "\n"
                             (map (fn [n]
                                    (str "  " (display-id n plan-filter) " — " (node-title n)))
                                  closeable-goals))))]
        (str (str/join "\n\n" (cond-> (vec wave-blocks)
                                conflict-block (conj conflict-block)
                                closeable-block (conj closeable-block)))
             "\n")))))

;; Hierarchical status output (`plans status`)

(defn sort-key
  "Order leading-index names (`01 ...`) numerically before unindexed names, then alphabetically."
  [name]
  (if-let [[_ num rest-name] (re-matches index-prefix-re name)]
    [0 (bigint num) (str/lower-case rest-name)]
    [1 0N (str/lower-case name)]))

(defn entry-deps
  "Set of sibling entry names that `entry` depends on via `needs`."
  [entry others]
  (let [wanted (set (for [node (:descendants entry)
                          target (resolved-links node "needs")]
                      target))]
    (set (for [other others
               :when (and (not= (:name other) (:name entry))
                          (some #(contains? wanted (:id %)) (:descendants other)))]
           (:name other)))))

(defn topo-order
  "Order sibling entries topologically using `aysylu/loom`, breaking ties by index/name."
  [entries]
  (let [dg (apply lg/digraph
                  (concat (map :name entries)
                          (for [entry entries
                                dep-name (entry-deps entry entries)]
                            [(:name entry) dep-name])))]
    (first
     (reduce (fn [[ordered remaining] _]
               (let [rem-names (set (map :name remaining))
                     available (filter #(not-any? rem-names (lg/successors dg (:name %)))
                                       remaining)
                     pool (if (seq available) available remaining)
                     chosen (first (sort-by #(sort-key (:name %)) pool))]
                 [(conj ordered chosen) (vec (remove #(= (:name %) (:name chosen)) remaining))]))
             [[] (vec entries)]
             (range (count entries))))))

(defn path-parts [p]
  (if (str/blank? (str p)) [] (mapv str (fs/components p))))

(defn entries-in
  "Direct node files and direct subdirectories under `base-dir`."
  [base-dir nodes]
  (let [base (fs/path base-dir)
        under (keep (fn [n]
                      (when (fs/starts-with? (:where n) base)
                        (let [rel (path-parts (fs/relativize base (:where n)))]
                          (when (seq rel) [rel n]))))
                    nodes)
        direct-nodes (for [[rel n] under
                           :when (= 1 (count rel))]
                       {:name (first rel)
                        :label (node-title n)
                        :node n
                        :descendants [n]})
        direct-dirs (->> under
                         (filter #(> (count (first %)) 1))
                         (group-by (comp first first))
                         (sort-by key)
                         (map (fn [[subdir items]]
                                {:name subdir
                                 :label subdir
                                 :node nil
                                 :descendants (mapv second items)})))]
    (vec (concat direct-nodes direct-dirs))))

(defn gate-node-ids
  "Return the set of canonical IDs for `proposed` nodes that directly block an `approved` or `in-progress` downstream node."
  [graph]
  (let [all-nodes (or (::all-nodes (meta graph)) (vals graph))]
    (set
     (for [downstream all-nodes
           :when (contains? #{"approved" "in-progress"} (node-state downstream))
           dep-id (resolved-links downstream "needs")
           :let [dep (get graph dep-id)]
           :when (and dep (= "proposed" (node-state dep)))]
       dep-id))))

(defn node-status-badge
  ([node graph stale-map]
   (node-status-badge node graph stale-map (gate-node-ids graph)))
  ([node graph stale-map gate-ids]
   (let [st (node-state node)
         waiting (mapv #(format-ref (:plan node) %) (waiting-on node graph))
         goal? (not (actionable-node? node))
         gate? (and (= "proposed" st) (contains? gate-ids (:id node)))
         stale (get stale-map (:id node))
         stale-suffix (when (and stale (seq (:commits stale)))
                        (str ", ⚠️ stale (" (count (:commits stale)) ")"))
         [icon detail]
         (if goal?
           (case st
             "implemented" ["✅ 🎯" "goal, implemented"]
             "in-progress" ["🔨 🎯" "goal, in-progress"]
             "approved" (if (empty? waiting)
                          ["🟢 🎯" "goal, closeable"]
                          ["⏳ 🎯" (str "goal, waiting on " (str/join ", " waiting))])
             "proposed" [(if gate? "🚧 🎯" "🎯")
                         (str "goal, proposed"
                              (when gate? ", gate")
                              (when (seq waiting)
                                (str ", needs " (str/join ", " waiting))))]
             "dropped" ["➖ 🎯" "goal, dropped"]
             ["🎯" st])
           (case st
             "implemented" ["✅" "implemented"]
             "in-progress" ["🔨" "in-progress"]
             "approved" (if (empty? waiting)
                          ["🟢" "ready"]
                          ["⏳" (str "blocked on " (str/join ", " waiting))])
             "proposed" [(if gate? "🚧" "📝")
                         (str "proposed"
                              (when gate? ", gate")
                              (when (seq waiting)
                                (str ", needs " (str/join ", " waiting))))]
             "dropped" ["➖" "dropped"]
             ["➖" st]))]
     [icon (str detail stale-suffix)])))

(defn group-status-badge [nodes]
  (let [total (count nodes)
        done (count (filter done-node? nodes))
        open-count (count (filter open-node? nodes))]
    (cond
      (zero? open-count) (str "✅ " done "/" total)
      (pos? done) (str "🟡 " done "/" total " done")
      :else (str "📋 " done "/" total " done"))))

(defn status-totals [nodes graph]
  (let [open-nodes (filter open-node? nodes)
        ready-count (count (filter #(and (actionable-node? %)
                                         (= "approved" (node-state %))
                                         (empty? (waiting-on % graph)))
                                   nodes))
        closeable-count (count (filter #(closeable-goal? % graph) nodes))
        blocked-count (count (filter #(and (= "approved" (node-state %))
                                           (seq (waiting-on % graph)))
                                     nodes))
        in-progress-count (count (filter #(= "in-progress" (node-state %)) nodes))
        proposed-count (count (filter #(= "proposed" (node-state %)) nodes))
        implemented-count (count (filter #(= "implemented" (node-state %)) nodes))
        dropped-count (count (filter #(= "dropped" (node-state %)) nodes))]
    {:total (count nodes)
     :open (count open-nodes)
     :ready ready-count
     :closeable closeable-count
     :blocked blocked-count
     :in_progress in-progress-count
     :proposed proposed-count
     :implemented implemented-count
     :dropped dropped-count}))

(defn format-totals-line [{:keys [total open ready closeable blocked in_progress proposed implemented dropped]}]
  (str "Total: " total
       " | open: " open
       " (ready: " ready
       ", blocked: " blocked
       ", in-progress: " in_progress
       ", proposed: " proposed
       (when (pos? (or closeable 0))
         (str ", closeable: " closeable))
       ")"
       " | implemented: " implemented
       " | dropped: " dropped))

(defn render-tree-entries
  ([base-dir nodes graph stale-map open-only? prefix]
   (render-tree-entries base-dir nodes graph stale-map (gate-node-ids graph) open-only? prefix))
  ([base-dir nodes graph stale-map gate-ids open-only? prefix]
   (let [entries (topo-order (entries-in base-dir nodes))
         filtered (if open-only?
                    (filter #(some open-node? (:descendants %)) entries)
                    entries)
         cnt (count filtered)]
     (mapcat (fn [idx entry]
               (let [last? (= idx (dec cnt))
                     branch (if last? "└── " "├── ")
                     child-prefix (str prefix (if last? "    " "│   "))]
                 (if-let [n (:node entry)]
                   (let [[icon detail] (node-status-badge n graph stale-map gate-ids)]
                     [(str prefix branch icon " " (node-title n) " `" (:slug n) "` [" detail "]")])
                   (let [subdir (str base-dir "/" (:name entry))
                         header (str prefix branch (:label entry) "/ (" (group-status-badge (:descendants entry)) ")")]
                     (cons header
                           (render-tree-entries subdir (:descendants entry) graph stale-map gate-ids open-only? child-prefix))))))
             (range cnt)
             filtered))))

(defn status-json-data [graph {:keys [plan-filter open-only? stale-map]}]
  (let [nodes (select-nodes graph plan-filter)
        visible (if open-only? (filterv open-node? nodes) nodes)
        totals (status-totals nodes graph)
        gate-ids (gate-node-ids graph)]
    {:totals totals
     :nodes (mapv (fn [n]
                    (let [waiting (waiting-on n graph)
                          stale (get stale-map (:id n))]
                      (cond-> {:id (:id n)
                               :slug (:slug n)
                               :plan (:plan n)
                               :title (node-title n)
                               :where (:where n)
                               :state (node-state n)
                               :actionable (actionable-node? n)
                               :ready (and (actionable-node? n)
                                           (= "approved" (node-state n))
                                           (empty? waiting))
                               :closeable (closeable-goal? n graph)
                               :waiting_on (mapv #(format-ref (:plan n) %) waiting)
                               :touches (node-touches n)}
                        (contains? gate-ids (:id n))
                        (assoc :gate true)
                        (and stale (seq (:commits stale)))
                        (assoc :stale true :stale_commits (:commits stale)))))
                  visible)}))

(defn status-report
  "Render a progressive-disclosure status report for all plans or one named plan."
  [graph {:keys [plan-filter open-only? stale-map]}]
  (let [nodes (vec (vals graph))
        by-plan (group-by :plan nodes)
        all-plans (sort (keys by-plan))
        selected (if plan-filter
                   (filter #(= % plan-filter) all-plans)
                   all-plans)
        selected-nodes (vec (mapcat #(get by-plan %) selected))
        gate-ids (gate-node-ids graph)
        totals-line (when (seq selected-nodes)
                      (format-totals-line (status-totals selected-nodes graph)))
        blocks (keep (fn [p]
                       (let [pnodes (get by-plan p)
                             visible (if open-only? (filter open-node? pnodes) pnodes)]
                         (when (seq visible)
                           (let [header (str p "/ (" (group-status-badge pnodes) ")")
                                 lines (render-tree-entries p pnodes graph stale-map gate-ids open-only? "")]
                             (str/join "\n" (cons header lines))))))
                     selected)]
    (cond
      (and plan-filter (empty? selected))
      {:error (str "no plan named `" plan-filter "`")}

      (empty? blocks)
      {:output (if totals-line
                 (str totals-line "\n\nNo matching open nodes.\n")
                 "No matching plans.\n")}

      :else
      {:output (str totals-line "\n\n" (str/join "\n\n" blocks) "\n")})))

;; Graph export (`plans graph`)

(defn safe-id [prefix s]
  (str prefix "_" (str/replace (str/lower-case s) #"[^a-z0-9]+" "_")))

(defn escape-mermaid-label [s]
  (-> (str s)
      (str/replace "\"" "'")
      (str/replace "\n" " ")))

(defn escape-dot-label [s]
  (-> (str s)
      (str/replace "\\" "\\\\")
      (str/replace "\"" "\\\"")
      (str/replace "\n" " ")))

(defn render-mermaid-tree [base-dir nodes indent]
  (let [entries (topo-order (entries-in base-dir nodes))]
    (mapcat (fn [entry]
              (if-let [n (:node entry)]
                [(str indent (safe-id "n" (:id n)) "[\"" (escape-mermaid-label (node-title n)) "\"]")]
                (let [subdir (str base-dir "/" (:name entry))
                      sg-id (safe-id "sg" subdir)
                      inner (render-mermaid-tree subdir (:descendants entry) (str indent "  "))]
                  (concat [(str indent "subgraph " sg-id "[\"" (escape-mermaid-label (:label entry)) "\"]")]
                          inner
                          [(str indent "end")]))))
            entries)))

(defn render-dot-tree [base-dir nodes indent]
  (let [entries (topo-order (entries-in base-dir nodes))]
    (mapcat (fn [entry]
              (if-let [n (:node entry)]
                [(str indent "\"" (escape-dot-label (:id n)) "\" [label=\"" (escape-dot-label (node-title n)) "\"];")]
                (let [subdir (str base-dir "/" (:name entry))
                      sg-id (safe-id "cluster" subdir)
                      inner (render-dot-tree subdir (:descendants entry) (str indent "  "))]
                  (concat [(str indent "subgraph " sg-id " {")
                           (str indent "  label=\"" (escape-dot-label (:label entry)) "\";")]
                          inner
                          [(str indent "}")]))))
            entries)))

(defn topo-order-reps
  "Order collapsed graph representatives topologically along lifted `[from-id to-id]` edges,
  breaking ties by `sort-key` on `:sort-name`."
  [reps edges]
  (let [rep-ids (set (map :id reps))
        dg (apply lg/digraph
                  (concat (map :id reps)
                          (for [[from-id to-id] edges
                                :when (and (contains? rep-ids from-id)
                                           (contains? rep-ids to-id)
                                           (not= from-id to-id))]
                            [to-id from-id])))]
    (first
     (reduce (fn [[ordered remaining] _]
               (let [rem-ids (set (map :id remaining))
                     available (filter #(not-any? rem-ids (lg/successors dg (:id %)))
                                       remaining)
                     pool (if (seq available) available remaining)
                     chosen (first (sort-by #(sort-key (:sort-name %)) pool))]
                 [(conj ordered chosen) (vec (remove #(= (:id %) (:id chosen)) remaining))]))
             [[] (vec reps)]
             (range (count reps))))))

(defn lift-edges
  "Lift `needs:` edges among `nodes` through `node->rep`, dropping self-edges and duplicates."
  [nodes node->rep]
  (let [visible-by-id (into {} (map (juxt :id identity)) nodes)]
    (->> (for [n (sort-by :id nodes)
               :let [to-id (:id (get node->rep (:id n)))]
               dep-id (resolved-links n "needs")
               :when (contains? visible-by-id dep-id)
               :let [from-id (:id (get node->rep dep-id))]
               :when (and from-id to-id (not= from-id to-id))]
           [from-id to-id])
         distinct
         (sort-by identity)
         vec)))

(defn collapse-to-plan-level
  "Collapse `nodes` into one representative per plan and lift cross-plan `needs:` edges."
  [graph nodes]
  (let [by-plan (group-by :plan nodes)
        plans (sort (keys by-plan))
        plan-reps (into {}
                        (map (fn [p]
                               (let [pnodes (get by-plan p)
                                     ov (or (first (filter plan-overview-node? pnodes))
                                            (first (filter plan-overview-node? (select-nodes graph p))))]
                                 [p (if ov
                                      {:id (:id ov) :title (node-title ov) :plan p :sort-name p}
                                      {:id p :title p :plan p :sort-name p})])))
                        plans)
        node->rep (into {} (map (fn [n] [(:id n) (get plan-reps (:plan n))])) nodes)
        edges (lift-edges nodes node->rep)
        ordered (topo-order-reps (mapv #(get plan-reps %) plans) edges)]
    {:reps ordered
     :edges edges}))

(defn collapse-to-domain-level
  "Collapse leaves into their enclosing domain overview (or synthetic domain/plan representative)
  and lift cross-domain and cross-plan `needs:` edges."
  [nodes]
  (let [by-plan (group-by :plan nodes)
        plans (sort (keys by-plan))
        node->rep
        (into {}
              (mapcat
               (fn [p]
                 (let [pnodes (get by-plan p)
                       ov-by-dir (into {}
                                       (map (fn [n] [(rel-dir (:where n)) n]))
                                       (filter :pure-goal-file? (sort-by :where pnodes)))
                       has-subdirs? (boolean (some #(> (count (relpath-parts (:where %))) 2) pnodes))
                       rep-for
                       (fn [n]
                         (let [parts (relpath-parts (:where n))]
                           (cond
                             (:pure-goal-file? n)
                             {:id (:id n)
                              :title (node-title n)
                              :plan p
                              :sort-name (if (= 2 (count parts))
                                           (:slug n)
                                           (str/join "/" (subvec parts 1 (dec (count parts)))))}

                             (> (count parts) 2)
                             (let [subdir-count (dec (count parts))
                                   ancestors (mapv (fn [k] (str/join "/" (subvec parts 0 k)))
                                                   (range subdir-count 1 -1))
                                   enclosing-ov (some #(get ov-by-dir %) ancestors)]
                               (if enclosing-ov
                                 (let [ov-parts (relpath-parts (:where enclosing-ov))]
                                   {:id (:id enclosing-ov)
                                    :title (node-title enclosing-ov)
                                    :plan p
                                    :sort-name (str/join "/" (subvec ov-parts 1 (dec (count ov-parts))))})
                                 (let [top-dir-name (nth parts 1)
                                       top-dir-id (str p "/" top-dir-name)]
                                   {:id top-dir-id
                                    :title top-dir-name
                                    :plan p
                                    :sort-name top-dir-name})))

                             (not has-subdirs?)
                             (if-let [plan-ov (get ov-by-dir p)]
                               {:id (:id plan-ov)
                                :title (node-title plan-ov)
                                :plan p
                                :sort-name (:slug plan-ov)}
                               {:id p
                                :title p
                                :plan p
                                :sort-name p})

                             :else
                             {:id (:id n)
                              :title (node-title n)
                              :plan p
                              :sort-name (fs/file-name (:where n))})))]
                   (map (fn [n] [(:id n) (rep-for n)]) pnodes)))
               plans))
        edges (lift-edges nodes node->rep)
        reps-by-plan (into {}
                           (map (fn [p]
                                  (let [p-reps (->> (get by-plan p)
                                                    (map #(get node->rep (:id %)))
                                                    (reduce (fn [acc r]
                                                              (if (contains? acc (:id r)) acc (assoc acc (:id r) r)))
                                                            {})
                                                    vals
                                                    vec)]
                                    [p (topo-order-reps p-reps edges)])))
                           plans)]
    {:plans (vec plans)
     :reps-by-plan reps-by-plan
     :edges edges}))

(defn render-flat-reps [format reps indent]
  (case format
    "dot"
    (map (fn [r]
           (str indent "\"" (escape-dot-label (:id r)) "\" [label=\"" (escape-dot-label (:title r)) "\"];"))
         reps)
    (map (fn [r]
           (str indent (safe-id "n" (:id r)) "[\"" (escape-mermaid-label (:title r)) "\"]"))
         reps)))

(defn render-graph-document [format direction body-lines edges]
  (case format
    "dot"
    (let [rankdir (if (= "LR" direction) "  rankdir=LR;" "  rankdir=TB;")
          edge-lines (map (fn [[from to]]
                            (str "  \"" (escape-dot-label from) "\" -> \"" (escape-dot-label to) "\";"))
                          edges)]
      (str (str/join "\n" (concat ["digraph plans {" rankdir] body-lines edge-lines ["}"])) "\n"))

    (let [header (str "flowchart " (or direction "TD"))
          edge-lines (map (fn [[from to]]
                            (str "  " (safe-id "n" from) " --> " (safe-id "n" to)))
                          edges)]
      (str (str/join "\n" (concat [header] body-lines edge-lines)) "\n"))))

(defn graph-report
  "Generate a quoted Mermaid or DOT DAG from `needs` and directory subgraphs.
  Supports `:level` (`plan`, `domain`, or `leaf`), `:direction` (`TD` or `LR`), and `:open-only?`."
  [graph {:keys [plan-filter format level direction open-only?]}]
  (let [eff-level (or level "leaf")
        eff-direction (or direction "TD")
        eff-format (or format "mermaid")
        selected (select-nodes graph plan-filter)
        nodes (if open-only? (filterv open-node? selected) selected)]
    (case eff-level
      "plan"
      (let [{:keys [reps edges]} (collapse-to-plan-level graph nodes)
            body-lines (render-flat-reps eff-format reps "  ")]
        (render-graph-document eff-format eff-direction body-lines edges))

      "domain"
      (let [{:keys [plans reps-by-plan edges]} (collapse-to-domain-level nodes)
            body-lines
            (mapcat (fn [p]
                      (let [p-reps (get reps-by-plan p)]
                        (if (= 1 (count plans))
                          (render-flat-reps eff-format p-reps "  ")
                          (case eff-format
                            "dot"
                            (concat [(str "  subgraph " (safe-id "cluster" p) " {")
                                     (str "    label=\"" (escape-dot-label p) "\";")]
                                    (render-flat-reps eff-format p-reps "    ")
                                    ["  }"])
                            (concat [(str "  subgraph " (safe-id "sg" p) "[\"" (escape-mermaid-label p) "\"]")]
                                    (render-flat-reps eff-format p-reps "    ")
                                    ["  end"])))))
                    plans)]
        (render-graph-document eff-format eff-direction body-lines edges))

      ;; default: leaf
      (let [node-set (set (map :id nodes))
            by-plan (group-by :plan nodes)
            plans (sort (keys by-plan))
            edges (for [n (sort-by :id nodes)
                        dep-id (resolved-links n "needs")
                        :when (contains? node-set dep-id)]
                    [dep-id (:id n)])
            body-lines
            (case eff-format
              "dot"
              (mapcat (fn [p]
                        (if (= 1 (count plans))
                          (render-dot-tree p (get by-plan p) "  ")
                          (concat [(str "  subgraph " (safe-id "cluster" p) " {")
                                   (str "    label=\"" (escape-dot-label p) "\";")]
                                  (render-dot-tree p (get by-plan p) "    ")
                                  ["  }"])))
                      plans)
              (mapcat (fn [p]
                        (if (= 1 (count plans))
                          (render-mermaid-tree p (get by-plan p) "  ")
                          (concat [(str "  subgraph " (safe-id "sg" p) "[\"" (escape-mermaid-label p) "\"]")]
                                  (render-mermaid-tree p (get by-plan p) "    ")
                                  ["  end"])))
                      plans))]
        (render-graph-document eff-format eff-direction body-lines edges)))))

;; PostToolUse hook (`plans hook`)

(defn hook-non-node-path?
  "Return true when `rest-path` is an exempted non-node document (`README.md`, `<plan>/**/_*-decisions.md`, or `<plan>/**/_data/**`)."
  [rest-path]
  (let [parts (str/split (str/replace (str rest-path) "\\" "/") #"/")]
    (or (readme-file? rest-path)
        (data-path? rest-path)
        (and (> (count parts) 1) (decisions-file? rest-path)))))

(defn hook-extract-explicit-id
  "Extract an explicit frontmatter `id` from raw Markdown text, or return nil."
  [text]
  (let [[block _ fm-problems] (split-frontmatter text)]
    (when (and block (empty? fm-problems))
      (let [[doc yaml-problems] (parse-yaml-block block)
            id (when (and (empty? yaml-problems) (map? doc))
                 (get doc "id"))]
        (when (non-blank-string? id)
          id)))))

(defn hook-derive-full-id
  "Derive canonical `<plan>/<slug>` ID from `rest-path` and optional explicit `node-id`."
  ([rest-path] (hook-derive-full-id rest-path nil))
  ([rest-path node-id]
   (let [parts (str/split (str/replace (str rest-path) "\\" "/") #"/")
         stem (fs/strip-ext (fs/file-name rest-path))
         slug (or node-id (derive-node-slug rest-path stem))]
     (if (> (count parts) 1)
       (str (first parts) "/" slug)
       slug))))

(defn resolve-hook-target
  "Resolve `{:root <project-root> :folder <plan-root> :rest <rel-path>}` for a PostToolUse `file-path`, or nil.
  Anchors against `project-dir` when `file-path` is under `<project-dir>/<folder>/`, and otherwise falls back
  to shortest-suffix matching on `/<folder>/` so ancestor directories sharing the plan root name do not mis-match."
  [file-path folder project-dir cwd]
  (when (and (non-blank-string? file-path) (str/ends-with? file-path ".md"))
    (let [norm-path (str/replace file-path "\\" "/")
          norm-cwd (str/replace (str/replace (str (or cwd "")) "\\" "/") #"/+$" "")
          abs-path (if (str/starts-with? norm-path "/")
                     norm-path
                     (str norm-cwd "/" norm-path))
          norm-folder (-> (or folder default-plans-dir)
                          (str/replace "\\" "/")
                          (str/replace #"/+$" "")
                          (str/replace #"^\./" ""))
          norm-proj (when (non-blank-string? project-dir)
                      (-> project-dir
                          (str/replace "\\" "/")
                          (str/replace #"/+$" "")))
          anchored-prefix (when (non-blank-string? norm-proj)
                            (str norm-proj "/" norm-folder "/"))]
      (when (non-blank-string? norm-folder)
        (if (and anchored-prefix (str/starts-with? abs-path anchored-prefix))
          (let [rest-path (subs abs-path (count anchored-prefix))]
            (when (non-blank-string? rest-path)
              {:root norm-proj :folder norm-folder :rest rest-path}))
          (let [needle (str "/" norm-folder "/")]
            (when-let [idx (str/last-index-of abs-path needle)]
              (let [root (subs abs-path 0 idx)
                    rest-path (subs abs-path (+ idx (count needle)))]
                (when (non-blank-string? rest-path)
                  {:root root :folder norm-folder :rest rest-path})))))))))

(defn hook-names-file?
  "Whether a structured finding is about the node at `rest-path` (by exact `:where` or `:nodes` membership)."
  ([finding rest-path] (hook-names-file? finding rest-path nil))
  ([finding rest-path node-id]
   (let [fid (hook-derive-full-id rest-path node-id)]
     (or (= rest-path (:where finding))
         (boolean (some #(= fid %) (:nodes finding)))))))

(defn hook-choose
  "The findings to report: the written file's own, and the others not yet reported, if it has none."
  ([findings rest-path reported] (hook-choose findings rest-path reported nil))
  ([findings rest-path reported node-id]
   (let [own (->> findings
                  (filter #(hook-names-file? % rest-path node-id))
                  (mapv format-problem))
         others (if (seq own)
                  []
                  (->> findings
                       (remove #(hook-names-file? % rest-path node-id))
                       (map format-problem)
                       (remove #(contains? reported %))
                       vec))]
     [own others])))

(defn hook-remembered
  "What counts as reported after this write: only findings still standing, so one that returns is shown again."
  [findings reported shown]
  (let [standing (map format-problem findings)
        shown-set (set shown)]
    (set (filter #(or (contains? reported %) (contains? shown-set %)) standing))))

(defn hook-message [folder rest-path own others]
  (when (or (seq own) (seq others))
    (str/join
     "\n"
     (concat
      [(str "Plans check (`" hook-skill "`) after writing " folder "/" rest-path ", which the edit leaves inconsistent:")]
      (map #(str "- " %) own)
      (when (seq others) [(str "Elsewhere in " folder "/:")])
      (map #(str "- " %) others)
      ["The edit went ahead. Fix these, or carry on if later nodes will; once the graph is done, run `plans check`."]))))

(def hook-envelope-specs
  "PostToolUse wire-protocol metadata aligned to `agent-harness-specs`."
  {:claude-hook-specific
   {:file-path-keys ["file_path" "Path" "path"]
    :session-id-keys ["session_id" "sessionId"]
    :project-dir-keys ["workspaceRoot"]}

   :antigravity-protojson
   {:file-path-keys ["Path" "file_path" "path"]
    :session-id-keys ["conversationId" "session_id"]
    :project-dir-keys ["workspacePaths"]}

   :portable-agent-plugin
   {:file-path-keys ["file_path" "Path" "path"]
    :session-id-keys ["session_id"]
    :project-dir-keys []}})

(defn hook-envelope-style
  "Detect the `agent-harness-specs` wire envelope style from a PostToolUse event map."
  [event]
  (if-not (map? event)
    :claude-hook-specific
    (cond
      (or (map? (get event "toolCall"))
          (contains? event "conversationId")
          (contains? event "workspacePaths"))
      :antigravity-protojson

      (and (contains? event "tool_result")
           (not (contains? event "tool_response"))
           (not (contains? event "hook_event_name")))
      :portable-agent-plugin

      :else
      :claude-hook-specific)))

(defn- first-non-blank-in
  [m ks]
  (when (map? m)
    (some #(let [v (get m %)]
             (when (non-blank-string? v) v))
          ks)))

(defn hook-extract-tool-input
  "Extract the tool input map from a PostToolUse event (`toolCall.args` for Antigravity, `tool_input` otherwise)."
  [event]
  (when (map? event)
    (let [args (when (= :antigravity-protojson (hook-envelope-style event))
                 (get-in event ["toolCall" "args"]))
          input (or (when (map? args) args)
                    (get event "tool_input"))]
      (when (map? input) input))))

(defn hook-extract-file-path
  "Extract the edited file path from a PostToolUse event payload across harnesses
  (`tool_input.{file_path,Path,path}` or Antigravity `toolCall.args.{Path,file_path,path}`)."
  [event]
  (let [style (hook-envelope-style event)
        keys-order (get-in hook-envelope-specs [style :file-path-keys])]
    (first-non-blank-in (hook-extract-tool-input event) keys-order)))

(defn hook-extract-session-id
  "Extract the session or conversation identifier from a PostToolUse event."
  [event]
  (let [style (hook-envelope-style event)
        keys-order (get-in hook-envelope-specs [style :session-id-keys])]
    (first-non-blank-in event keys-order)))

(defn hook-extract-project-dir
  "Resolve the project root from environment override or event payload (`workspacePaths[0]`, `workspaceRoot`)."
  [event env-project-dir]
  (or (when (non-blank-string? env-project-dir) env-project-dir)
      (when (map? event)
        (or (let [ws (get event "workspacePaths")]
              (when (sequential? ws)
                (first (filter non-blank-string? ws))))
            (let [wr (get event "workspaceRoot")]
              (when (non-blank-string? wr) wr))))))

(defn hook-extract-cwd
  "Resolve the hook working directory from the event payload (`cwd`) or process `env-cwd`."
  [event env-cwd]
  (or (when (map? event)
        (let [c (get event "cwd")]
          (when (non-blank-string? c) c)))
      env-cwd))

(defn hook-output
  "Format the PostToolUse stdout JSON payload matching the harness wire schema.
  Defaults to `:claude-hook-specific` when called with 1 argument."
  ([text]
   (hook-output text nil))
  ([text event]
   (when text
     (case (hook-envelope-style event)
       :antigravity-protojson
       (let [prev (when (map? event) (get event "result"))]
         {:overwriteResult (if (non-blank-string? prev)
                             (str prev "\n\n" text)
                             text)})

       :portable-agent-plugin
       {:additional_context text}

       {:hookSpecificOutput {:hookEventName "PostToolUse"
                             :additionalContext text}}))))

;; CLI argument parsing with babashka.cli

(def cli-spec
  {:dir         {:alias :C
                 :coerce [:string]
                 :default []
                 :desc "Run as if started in <dir> (repeatable)"}
   :plans       {:coerce :string
                 :desc "Root directory of the plan graph"}
   :open        {:coerce :boolean
                 :default false
                 :desc "Show only open nodes (status, graph commands)"}
   :stale       {:coerce :boolean
                 :default false
                 :desc "Check git history for stale observed-commit snapshots (check, status)"}
   :strict      {:coerce :boolean
                 :default false
                 :desc "Treat warnings as errors (check command)"}
   :json        {:coerce :boolean
                 :default false
                 :desc "Emit structured JSON output (check, ready, status)"}
   :format      {:coerce :string
                 :desc "Graph output format: mermaid or dot (graph command)"}
   :level       {:coerce :string
                 :desc "Graph granularity: plan, domain, or leaf (graph command)"}
   :direction   {:coerce :string
                 :desc "Graph layout direction: TD or LR (graph command)"}
   :help        {:alias :h
                 :coerce :boolean
                 :desc "Show usage help"}
   :command     {:coerce :string}
   :plan-filter {:coerce :string}})

(def ^:private valid-commands
  #{"check" "ready" "status" "graph" "hook"})

(def ^:private command-flag-rules
  [{:opt :open      :commands #{"status" "graph"}          :error "--open is only valid with status or graph"}
   {:opt :stale     :commands #{"check" "status"}          :error "--stale is only valid with check or status"}
   {:opt :strict    :commands #{"check"}                   :error "--strict is only valid with check"}
   {:opt :json      :commands #{"check" "ready" "status"}  :error "--json is only valid with check, ready, or status"}
   {:opt :format    :commands #{"graph"}                   :error "--format is only valid with graph"}
   {:opt :level     :commands #{"graph"}                   :error "--level is only valid with graph"}
   {:opt :direction :commands #{"graph"}                   :error "--direction is only valid with graph"}])

(def ^:private enum-option-rules
  [{:opt :format    :allowed #{"mermaid" "dot"}        :label "--format must be mermaid or dot"}
   {:opt :level     :allowed #{"plan" "domain" "leaf"} :label "--level must be plan, domain, or leaf"}
   {:opt :direction :allowed #{"TD" "LR"}              :label "--direction must be TD or LR"}])

(defn- validate-parsed-cli
  [opts extra]
  (let [cmd (:command opts)
        plan-filter (:plan-filter opts)]
    (or (when (some str/blank? (:dir opts))
          "-C requires a directory argument")
        (when (nil? cmd)
          usage-line)
        (when-not (contains? valid-commands cmd)
          (str "unknown command: " cmd))
        (when (and (= "hook" cmd) plan-filter)
          (str "unexpected argument: " plan-filter))
        (when (seq extra)
          (str "unexpected argument: " (first extra)))
        (some (fn [{:keys [opt commands error]}]
                (when (and (get opts opt) (not (contains? commands cmd)))
                  error))
              command-flag-rules)
        (some (fn [{:keys [opt allowed label]}]
                (when-let [v (get opts opt)]
                  (when-not (contains? allowed v)
                    (str label ", got: " v))))
              enum-option-rules)
        (when (and (contains? opts :plans) (str/blank? (:plans opts)))
          "--plans requires a directory argument"))))

(defn parse-args
  "Parse CLI arguments using `babashka.cli/parse-opts` into an options map or `{:error ...}`."
  [argv]
  (let [parse-error (volatile! nil)
        opts (cli/parse-opts argv
                             {:spec cli-spec
                              :restrict true
                              :repeated-opts true
                              :no-keyword-opts true
                              :args->opts [:command :plan-filter]
                              :error-fn (fn [{:keys [msg]}]
                                          (when-not @parse-error
                                            (vreset! parse-error msg)))})
        extra (:args (:org.babashka/cli (meta opts)))]
    (cond
      @parse-error
      {:error @parse-error}

      (:help opts)
      {:help true}

      :else
      (if-let [err (validate-parsed-cli opts extra)]
        {:error err}
        {:command (:command opts)
         :plan-filter (:plan-filter opts)
         :open-only? (boolean (:open opts))
         :stale? (boolean (:stale opts))
         :strict? (boolean (:strict opts))
         :json? (boolean (:json opts))
         :format (or (:format opts) "mermaid")
         :level (or (:level opts) "leaf")
         :direction (or (:direction opts) "TD")
         :plans (:plans opts)
         :dirs (:dir opts)}))))

;; The shell: the only functions that touch the file system, git, or streams

(defn rel-posix [root path]
  (str/replace (str (fs/relativize root path)) "\\" "/"))

(defn discover-plan-dirs
  "Return sequence of `[plan-name dir-path]` for every direct subdirectory under `root`."
  [root-path]
  (->> (fs/list-dir root-path)
       (filter fs/directory?)
       (sort-by fs/file-name)
       (map (fn [d] [(fs/file-name d) d]))))

(defn find-legacy-data-dirs
  "Find top-most legacy `data/` directories inside `plan-dir`, skipping `_data/` subtrees."
  [root-path plan-name plan-dir]
  (letfn [(walk [dir]
            (mapcat (fn [entry]
                      (when (fs/directory? entry)
                        (let [fname (fs/file-name entry)]
                          (cond
                            (= "_data" fname) nil
                            (= "data" fname) [{:plan plan-name
                                               :relpath (str (rel-posix root-path entry) "/")}]
                            :else (walk entry)))))
                    (sort-by fs/file-name (fs/list-dir dir))))]
    (vec (walk plan-dir))))

(defn read-plan
  "Read all plan nodes under `root`, reserved non-node docs, and stray root markdown files. `plan-filter` is recorded for matching."
  ([root] (read-plan root nil))
  ([root plan-filter]
   (let [root-path (fs/path root)
         all-plan-dirs (discover-plan-dirs root-path)
         matched (if plan-filter
                   (filter (fn [[pname _]] (= pname plan-filter)) all-plan-dirs)
                   all-plan-dirs)
         plan-entries (for [[plan-name dir] all-plan-dirs
                            path (sort (fs/glob dir "**.md"))
                            :let [relpath (rel-posix root-path path)]
                            :when (not (data-path? relpath))]
                        [plan-name path relpath])
         legacy-data-dirs (vec (mapcat (fn [[plan-name dir]]
                                         (find-legacy-data-dirs root-path plan-name dir))
                                       all-plan-dirs))
         node-paths (remove (fn [[_ path _]] (or (readme-file? path) (decisions-file? path)))
                            plan-entries)
         plan-reserved-docs (for [[plan-name path relpath] plan-entries
                                  :when (or (readme-file? path) (decisions-file? path))]
                              {:plan plan-name
                               :relpath relpath
                               :text (slurp (str path))})
         root-md-paths (sort (fs/glob root-path "*.md"))
         root-reserved-docs (for [path root-md-paths
                                  :when (readme-file? path)]
                              {:plan nil
                               :relpath (rel-posix root-path path)
                               :text (slurp (str path))})
         files (mapv (fn [[plan path relpath]]
                       (let [text (slurp (str path))
                             [block body fm-problems] (split-frontmatter text)
                             [doc yaml-problems] (if block (parse-yaml-block block) [nil []])]
                         {:plan plan
                          :relpath relpath
                          :stem (fs/strip-ext (fs/file-name path))
                          :text text
                          :document doc
                          :body body
                          :problems (into fm-problems yaml-problems)}))
                     node-paths)
         strays (if plan-filter
                  []
                  (vec (for [path root-md-paths
                             :when (not (readme-file? path))]
                         (rel-posix root-path path))))]
     {:files files
      :strays strays
      :reserved-docs (vec (concat root-reserved-docs plan-reserved-docs))
      :plan-dirs (mapv first all-plan-dirs)
      :legacy-data-dirs legacy-data-dirs
      :matched-plans (count matched)})))

(defn- markdown-file-path? [path]
  (let [lname (str/lower-case (fs/file-name path))]
    (or (str/ends-with? lname ".md")
        (str/ends-with? lname ".markdown"))))

(defn parse-markdown-xml
  "Parse frontmatter-blanked Markdown `text` via `cmark-gfm --sourcepos --to xml`."
  [text]
  (let [res (p/shell {:in (blank-frontmatter text) :out :string :err :string :continue true}
                     "cmark-gfm" "--sourcepos" "--to" "xml"
                     "--extension" "table" "--extension" "strikethrough"
                     "--extension" "autolink" "--extension" "tasklist")]
    (when (zero? (:exit res))
      (xml/parse-str (:out res) :support-dtd false))))

(defn- find-directory-readme [dir-path]
  (when (fs/directory? dir-path)
    (first (sort (filter #(and (fs/regular-file? %) (readme-file? %))
                         (fs/list-dir dir-path))))))

(defn collect-link-check-inputs
  "Parse selected plan Markdown sources with `cmark-gfm` and resolve referenced relative targets
  with memoization so every referenced file is parsed at most once."
  [root raw graph plan-filter]
  (let [abs-root (fs/normalize (fs/absolutize (fs/path root)))
        node-by-where (into {} (map (juxt :where :id)) (or (::all-nodes (meta graph)) (vals graph)))
        selected-files (filter (fn [{:keys [plan]}]
                                 (or (nil? plan-filter) (= plan-filter plan)))
                               (:files raw))
        selected-reserved (filter (fn [{:keys [plan]}]
                                    (if plan-filter
                                      (= plan-filter plan)
                                      true))
                                  (:reserved-docs raw))
        raw-sources (concat
                     (map (fn [{:keys [relpath plan text]}]
                            {:where relpath
                             :plan plan
                             :node (get node-by-where relpath)
                             :text text
                             :abs-path (fs/normalize (fs/path abs-root relpath))})
                          selected-files)
                     (map (fn [{:keys [relpath plan text]}]
                            {:where relpath
                             :plan plan
                             :node nil
                             :text text
                             :abs-path (fs/normalize (fs/path abs-root relpath))})
                          selected-reserved))
        parsed-sources (mapv (fn [{:keys [abs-path text] :as src}]
                               (let [doc (parse-markdown-xml text)
                                     anchors (extract-doc-anchors doc)
                                     links (extract-doc-links doc)]
                                 (assoc src
                                        :abs-key (str abs-path)
                                        :anchors anchors
                                        :links links)))
                             raw-sources)
        anchor-cache (atom (into {} (map (juxt :abs-key :anchors)) parsed-sources))
        anchors-for-md! (fn [md-path]
                          (let [k (str md-path)]
                            (if (contains? @anchor-cache k)
                              (get @anchor-cache k)
                              (let [a (try
                                        (extract-doc-anchors (parse-markdown-xml (slurp k)))
                                        (catch Exception _ #{}))]
                                (swap! anchor-cache assoc k a)
                                a))))
        target-cache (atom {})
        probe-target! (fn [abs-target need-anchors?]
                        (let [k (str abs-target)
                              existing (get @target-cache k)
                              base (or existing
                                       (let [exists? (fs/exists? abs-target)
                                             dir? (and exists? (fs/directory? abs-target))
                                             md? (and exists? (fs/regular-file? abs-target) (markdown-file-path? abs-target))
                                             disp (rel-posix abs-root abs-target)]
                                         {:exists? exists?
                                          :directory? dir?
                                          :markdown? md?
                                          :display-target disp}))
                              enriched (cond
                                         (not need-anchors?)
                                         base

                                         (and (:markdown? base) (not (contains? base :anchors)))
                                         (assoc base :anchors (anchors-for-md! abs-target))

                                         (and (:directory? base) (not (contains? base :has-readme?)))
                                         (if-let [readme (find-directory-readme abs-target)]
                                           (let [norm-readme (fs/normalize readme)]
                                             (assoc base
                                                    :has-readme? true
                                                    :readme-display (rel-posix abs-root norm-readme)
                                                    :readme-anchors (anchors-for-md! norm-readme)))
                                           (assoc base :has-readme? false))

                                         :else base)]
                          (when (not= enriched existing)
                            (swap! target-cache assoc k enriched))
                          k))
        resolved-sources
        (mapv (fn [{:keys [where plan node abs-path anchors links]}]
                (let [src-dir (fs/parent abs-path)
                      resolved-links
                      (mapv (fn [{:keys [raw-path raw-fragment] :as lnk}]
                              (let [path-res (decode-percent-uri (or raw-path ""))]
                                (if (and (:ok path-res) (not (str/blank? (:ok path-res))))
                                  (if-let [abs-target (try
                                                        (fs/normalize (fs/path src-dir (:ok path-res)))
                                                        (catch Exception _ nil))]
                                    (assoc lnk :target-key (probe-target! abs-target (boolean raw-fragment)))
                                    lnk)
                                  lnk)))
                            links)]
                  {:where where
                   :plan plan
                   :node node
                   :anchors anchors
                   :links resolved-links}))
              parsed-sources)]
    {:sources resolved-sources
     :targets @target-cache}))

(defn compute-link-warnings
  "Validate relative Markdown links and GFM `#heading-slug` anchors across selected plan documents.
  Invoked only by `plans check`; degrades to a single `link-check-unavailable` warning if `cmark-gfm` is missing."
  [root raw graph plan-filter]
  (if-not (fs/which "cmark-gfm")
    [(make-problem "warning" "link-check-unavailable"
                   "cmark-gfm not found on PATH; skipping Markdown link validation")]
    (markdown-link-warnings (collect-link-check-inputs root raw graph plan-filter))))

(defn local-git-history?
  "Return true when `path` has at least one commit in `repo-dir`'s git history."
  [repo-dir path]
  (let [res (p/shell {:out :string :err :string :continue true}
                     "git" "-C" (str repo-dir) "log" "-n" "1" "--format=%H" "--" path)]
    (and (zero? (:exit res))
         (non-blank-string? (str/trim (or (:out res) ""))))))

(defn local-stale-touch?
  "Return true when `touch` refers to a local repository path to check with `git log`.
  Explicit `<owner>/<repo>:<path>` entries are always treated as foreign and skipped.
  Bare `<owner>/<repo>` entries (two segments, no `:`, no `*`, no trailing `/`) are skipped
  when they neither exist under `repo-dir` nor have local git history."
  [repo-dir touch]
  (let [trimmed (str/trim (str touch))]
    (cond
      (str/blank? trimmed) false
      (repo-qualified-path? trimmed) false
      (bare-repo-ref? trimmed) (or (fs/exists? (fs/path repo-dir trimmed))
                                   (local-git-history? repo-dir trimmed))
      :else true)))

(defn check-node-staleness
  "Run `git log --oneline <observed-commit>..HEAD -- <local-touches...>` for an open node."
  [repo-dir node]
  (when (open-node? node)
    (let [sha (get-in node [:meta "observed-commit"])
          local-touches (filterv #(local-stale-touch? repo-dir %) (node-touches node))]
      (when (and (non-blank-string? sha) (seq local-touches))
        (let [cmd (into ["git" "-C" (str repo-dir) "log" "--oneline" (str sha "..HEAD") "--"] local-touches)
              res (apply p/shell {:out :string :err :string :continue true} cmd)]
          (if (zero? (:exit res))
            (let [commits (->> (str/split-lines (or (:out res) ""))
                               (remove str/blank?)
                               vec)]
              (when (seq commits)
                {:observed-commit sha :commits commits}))
            {:observed-commit sha :error (str/trim (or (:err res) "git log failed"))}))))))

(defn resolve-git-root
  "Resolve the git repository top-level directory containing `dir`, or nil if not inside a git work tree."
  [dir]
  (when (and dir (fs/directory? dir))
    (let [res (p/shell {:out :string :err :string :continue true}
                       "git" "-C" (str dir) "rev-parse" "--show-toplevel")]
      (when (zero? (:exit res))
        (let [top (str/trim (or (:out res) ""))]
          (when (non-blank-string? top)
            (fs/canonicalize top)))))))

(defn compute-staleness
  "Compute `{node-id stale-info}` for all open selected nodes when `--stale` is requested."
  ([root graph plan-filter]
   (compute-staleness root graph plan-filter nil))
  ([root graph plan-filter working-dir]
   (let [canon-root (fs/canonicalize root)
         repo-dir (or (when working-dir
                        (let [canon-wd (fs/canonicalize working-dir)]
                          (or (resolve-git-root canon-wd) canon-wd)))
                      (resolve-git-root canon-root)
                      (fs/parent canon-root)
                      canon-root)
         nodes (filter open-node? (select-nodes graph plan-filter))]
     (into {}
           (keep (fn [n]
                   (when-let [info (check-node-staleness repo-dir n)]
                     [(:id n) info]))
                 nodes)))))

(defn staleness-warnings [graph stale-map]
  (vec
   (for [[nid {:keys [observed-commit commits error]}] (sort-by key stale-map)
         :let [node (get graph nid)
               ctx {:where (:where node) :plan (:plan node) :node nid}]]
     (if error
       (make-problem "warning" "stale-check-failed"
                     (str "could not check `observed-commit` `" observed-commit "`: " error)
                     ctx)
       (make-problem "warning" "stale"
                     (str "`observed-commit` `" observed-commit "` is stale: "
                          (count commits) " commit(s) modified touched paths since " observed-commit)
                     (assoc ctx :commits commits))))))

(defn filter-load-problems [load-problems plan-filter]
  (if plan-filter
    (filterv #(= plan-filter (:plan %)) load-problems)
    load-problems))

(defn resolve-working-dir
  "Resolve a sequence of `-C <dir>` paths left-to-right (matching `git -C` semantics).
  Returns `{:dir <path-or-nil>}` or `{:error <message>}` if any step is not an existing directory."
  [dirs]
  (reduce (fn [{:keys [dir]} next-dir]
            (let [next-path (fs/path next-dir)
                  resolved (cond
                             (fs/absolute? next-path) next-path
                             dir (fs/path dir next-path)
                             :else next-path)]
              (if (fs/directory? resolved)
                {:dir resolved}
                (reduced {:error (str "cannot change to '" next-dir "': no such directory")}))))
          {:dir nil}
          dirs))

(defn read-plan-root-preference
  "Read `Plan root:` from `<dir>/.agents/skills/software-design-declarative-plan-graph.preferences.md` when present."
  [working-dir]
  (let [base (or working-dir (fs/cwd))
        prefs-path (fs/path base preferences-relpath)]
    (when (fs/regular-file? prefs-path)
      (parse-plan-root-preference (slurp (str prefs-path))))))

(defn resolve-plans-root
  "Resolve `plans-dir` relative to optional `-C` `working-dir`.
  When `plans-dir` is nil, checks `<dir>/.agents/skills/software-design-declarative-plan-graph.preferences.md`
  for `Plan root:` before falling back to `plans`."
  [working-dir plans-dir]
  (let [effective-dir (or plans-dir
                          (read-plan-root-preference working-dir)
                          default-plans-dir)
        p (fs/path effective-dir)]
    (if (and working-dir (not (fs/absolute? p)))
      (fs/path working-dir p)
      p)))

(defn missing-plan-root-message
  "Format the missing-plan-root error message, adding an `agents/plans` hint when default `plans/`
  is absent, no `Plan root:` preference is configured, and `agents/plans/` exists."
  [working-dir explicit-plans-dir configured-pref root]
  (let [base-msg (str "error: no plan folder at " root)
        alt (if working-dir
              (fs/path working-dir "agents" "plans")
              (fs/path "agents" "plans"))]
    (if (and (nil? explicit-plans-dir)
             (nil? configured-pref)
             (fs/directory? alt))
      (str base-msg
           "\nhint: found `agents/plans`; pass `--plans agents/plans` or set `- Plan root: agents/plans` in `"
           preferences-relpath "`")
      base-msg)))

(defn hook-reported-path [data-dir session]
  (when (and (non-blank-string? data-dir)
             (string? session)
             (re-matches session-id-re session))
    (fs/path data-dir "plans-check" session)))

(defn read-hook-reported [path]
  (if (and path (fs/regular-file? path))
    (try
      (->> (slurp (str path)) str/split-lines (remove str/blank?) set)
      (catch Exception _ #{}))
    #{}))

(defn write-hook-reported [path reported]
  (when path
    (try
      (fs/create-dirs (fs/parent path))
      (spit (str path) (str/join "" (map #(str % "\n") (sort reported))))
      (catch Exception _ nil))))

(defn resolve-hook-folder
  "Resolve the configured plan root folder from user then project preferences, defaulting to `plans`."
  [home-dir project-dir]
  (let [pref-for (fn [dir]
                   (when (non-blank-string? dir)
                     (let [p (fs/path dir preferences-relpath)]
                       (when (fs/regular-file? p)
                         (parse-plan-root-preference (slurp (str p)))))))]
    (or (pref-for project-dir)
        (pref-for home-dir)
        default-plans-dir)))

(defn run-hook
  "Execute the PostToolUse hook reading JSON from `*in*`. Always returns exit code 0."
  ([] (run-hook {}))
  ([{:keys [home project-dir plugin-data cwd]
     :or {home (System/getenv "HOME")
          project-dir (or (System/getenv "CLAUDE_PROJECT_DIR")
                          (System/getenv "GROK_WORKSPACE_ROOT"))
          plugin-data (or (System/getenv "CLAUDE_PLUGIN_DATA")
                          (System/getenv "PLUGIN_DATA")
                          (System/getenv "GROK_PLUGIN_DATA"))
          cwd (str (fs/cwd))}}]
   (try
     (let [raw-in (slurp *in*)
           event (if (str/blank? raw-in) {} (json/parse-string raw-in))
           file-path (hook-extract-file-path event)
           eff-project-dir (hook-extract-project-dir event project-dir)
           eff-cwd (hook-extract-cwd event cwd)
           folder (resolve-hook-folder home eff-project-dir)]
       (when-let [{:keys [root folder rest]} (resolve-hook-target file-path folder eff-project-dir eff-cwd)]
         (let [plans-root (fs/path root folder)]
           (when (and (fs/directory? plans-root) (not (hook-non-node-path? rest)))
             (let [node-path (fs/path plans-root rest)
                   [graph load-problems] (build (read-plan plans-root))
                   findings (into load-problems (check graph))
                   node-id (when (fs/regular-file? node-path)
                             (hook-extract-explicit-id (slurp (str node-path))))
                   store (hook-reported-path plugin-data (hook-extract-session-id event))
                   reported (read-hook-reported store)
                   [own others] (hook-choose findings rest reported node-id)
                   after (hook-remembered findings reported (into own others))]
               (when (not= after reported)
                 (write-hook-reported store after))
               (when-let [result (hook-output (hook-message folder rest own others) event)]
                 (println (json/generate-string result))))))))
     (catch Exception _ nil))
   0))

(defn -main [& argv]
  (let [parsed (parse-args argv)]
    (cond
      (:help parsed)
      (do (println usage-line)
          0)

      (:error parsed)
      (do (binding [*out* *err*] (println (str "error: " (:error parsed))))
          2)

      (= "hook" (:command parsed))
      (run-hook)

      :else
      (let [{working-dir :dir dir-error :error} (resolve-working-dir (:dirs parsed))]
        (if dir-error
          (do (binding [*out* *err*] (println (str "error: " dir-error)))
              2)
          (let [configured-pref (when (nil? (:plans parsed))
                                  (read-plan-root-preference working-dir))
                root (let [effective-dir (or (:plans parsed) configured-pref default-plans-dir)
                           p (fs/path effective-dir)]
                       (if (and working-dir (not (fs/absolute? p)))
                         (fs/path working-dir p)
                         p))]
            (if (not (fs/directory? root))
              (do (binding [*out* *err*]
                    (println (missing-plan-root-message working-dir (:plans parsed) configured-pref root)))
                  2)
              (let [{:keys [command plan-filter stale? strict? json?]} parsed
                    raw (read-plan root plan-filter)]
                (if (and plan-filter (zero? (:matched-plans raw)))
                  (do (binding [*out* *err*] (println (str "error: no plan named `" plan-filter "`")))
                      2)
                  (let [[graph all-load-problems] (build raw)
                        load-problems (filter-load-problems all-load-problems plan-filter)
                        errors (into load-problems (check graph plan-filter))
                        stale-map (if stale? (compute-staleness root graph plan-filter working-dir) {})
                        warnings (into (check-warnings graph plan-filter)
                                       (if stale? (staleness-warnings graph stale-map) []))]
                    (case command
                      "check"
                      (let [link-warns (compute-link-warnings root raw graph plan-filter)
                            all-warnings (into warnings link-warns)
                            failed? (or (seq errors) (and strict? (seq all-warnings)))]
                        (if json?
                          (do (println (json/generate-string {:ok (not failed?)
                                                              :errors errors
                                                              :warnings all-warnings}))
                              (if failed? 1 0))
                          (do (binding [*out* *err*]
                                (doseq [e errors]
                                  (println (format-problem e)))
                                (doseq [w all-warnings]
                                  (println (str "warning: " (format-problem w)))))
                              (if failed? 1 0))))

                      "ready"
                      (if (seq errors)
                        (do (binding [*out* *err*]
                              (doseq [e errors]
                                (println (format-problem e))))
                            1)
                        (do (if json?
                              (println (json/generate-string (ready-json-data graph plan-filter)))
                              (do (print (format-ready-report graph plan-filter))
                                  (flush)))
                            0))

                      "status"
                      (if (seq errors)
                        (do (binding [*out* *err*]
                              (doseq [e errors]
                                (println (format-problem e))))
                            1)
                        (if json?
                          (do (println (json/generate-string (status-json-data graph (assoc parsed :stale-map stale-map))))
                              0)
                          (let [{:keys [output error]} (status-report graph (assoc parsed :stale-map stale-map))]
                            (if error
                              (do (binding [*out* *err*] (println (str "error: " error))) 2)
                              (do (print output) (flush) 0)))))

                      "graph"
                      (if (seq errors)
                        (do (binding [*out* *err*]
                              (doseq [e errors]
                                (println (format-problem e))))
                            1)
                        (do (print (graph-report graph parsed))
                            (flush)
                            0)))))))))))))

(when (= *file* (System/getProperty "babashka.file"))
  (System/exit (apply -main *command-line-args*)))
