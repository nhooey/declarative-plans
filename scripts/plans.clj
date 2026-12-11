(ns plans
  "Check a project's declarative plan graph, list ready transitions, render status, and export graphs.

  Every plan lives in a domain-first nested tree under `plans/<plan>/` (or the
  configured plan root), with YAML frontmatter `state:` as the sole source of
  truth and inline Markdown sections separating state from transitions:

    ## Observed state   optional current-reality snapshot (anchored by `observed-commit`)
    ## Desired state    timeless checkable invariants (also serves as postconditions)
    ## Transition       idempotent reconciliation steps (omitted on pure goal nodes)

  Commands:
    [-C <dir>] check  [plan] [--plans <dir>] [--json] [--stale]
    [-C <dir>] ready  [plan] [--plans <dir>] [--json]
    [-C <dir>] status [plan] [--open] [--stale] [--plans <dir>] [--json]
    [-C <dir>] graph  [plan] [--plans <dir>] [--format mermaid|dot]

  Everything above `;; The shell` is pure: it takes values and returns new ones."
  (:require [babashka.cli :as cli]
            [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clj-yaml.core :as yaml]
            [clojure.string :as str]
            [loom.alg :as la]
            [loom.graph :as lg]
            [malli.core :as m]
            [malli.error :as me]
            [malli.transform :as mt])
  (:import [java.util Date]))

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
(def preferences-relpath ".agents/skills/software-design-declarative-plan-graph.preferences.md")
(def plan-root-pref-re #"^[-*\s]*[Pp]lan root:\s*`?([^`\s]+)")
(def usage-line
  "usage: plans [-C <dir>] <check|ready|status|graph> [plan] [--open] [--stale] [--json] [--format mermaid|dot] [--plans <dir>]")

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
  "Coerce a parsed YAML scalar to a string (preserving ISO-8601 for parsed dates)."
  [v]
  (cond
    (string? v) v
    (instance? Date v) (.toString (.toInstant ^Date v))
    (nil? v) ""
    :else (str v)))

(defn coerce-yaml-vector [v]
  (cond
    (sequential? v) (vec v)
    (nil? v) []
    :else [v]))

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

(def GitCommitSha
  [:and
   [:string {:decode/yaml coerce-yaml-scalar}]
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

(defn parse-body
  "Extract the first `# H1` title and set of lower-cased `## H2` headings, ignoring fenced code blocks."
  [body]
  (let [{:keys [title sections]}
        (reduce (fn [{:keys [fence title sections] :as acc} line]
                  (let [trimmed (str/trim line)]
                    (cond
                      (re-find #"^(?:```|~~~)" trimmed)
                      (let [marker (subs trimmed 0 3)]
                        (if (nil? fence)
                          (assoc acc :fence marker)
                          (if (str/starts-with? trimmed fence)
                            (assoc acc :fence nil)
                            acc)))

                      fence
                      acc

                      (and (nil? title) (re-matches #"^#\s+(.+)$" trimmed))
                      (let [[_ t] (re-matches #"^#\s+(.+)$" trimmed)]
                        (assoc acc :title (str/trim t)))

                      (re-matches #"^##\s+(.+)$" trimmed)
                      (let [[_ h] (re-matches #"^##\s+(.+)$" trimmed)]
                        (update acc :sections conj (str/lower-case (str/trim h))))

                      :else
                      acc)))
                {:fence nil :title nil :sections #{}}
                (str/split-lines (or body "")))]
    {:title title
     :sections sections}))

(defn node-state [node] (str (get-in node [:meta "state"] "")))
(defn open-node? [node] (contains? open-state-set (node-state node)))
(defn closed-node? [node] (contains? closed-state-set (node-state node)))
(defn done-node? [node] (= "implemented" (node-state node)))
(defn actionable-node? [node] (boolean (:has-transition? node)))

(defn node-title [node]
  (if (non-blank-string? (:title node))
    (:title node)
    (:slug node)))

(defn node-touches [node]
  (let [v (get-in node [:meta "touches"])]
    (if (sequential? v)
      (vec (remove str/blank? v))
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
  [{:keys [files strays reserved-docs]}]
  (let [parsed (mapv (fn [{:keys [plan relpath stem document body problems]}]
                       (let [[meta shape] (decode-frontmatter document)
                             all-probs (into (vec problems) shape)
                             explicit-id (get meta "id")
                             slug (if (non-blank-string? explicit-id)
                                    explicit-id
                                    (derive-node-slug relpath stem))
                             nid (full-id plan slug)
                             {:keys [title sections]} (parse-body body)
                             node {:id nid
                                   :slug slug
                                   :plan plan
                                   :where relpath
                                   :title title
                                   :sections sections
                                   :pure-goal-file? (overview-stem? stem)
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
                                    reserved-docs)]
    [(into {} (map (juxt :id identity)) nodes)
     (vec (concat file-problems duplicates stray-problems reserved-doc-problems))]))

;; Checking (Malli schema + body + plan-scoped links + lifecycle + loom cycles + directories-first)

(defn raw-links
  "Return the raw vector of link targets for `k` on `node`."
  [node k]
  (let [v (get-in node [:meta k])]
    (cond
      (sequential? v) (vec (remove str/blank? v))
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
        edges (for [node-id node-ids
                    target-id (resolved-links (get graph node-id) "needs")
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
    (Long/parseLong num)))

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
  (let [all-nodes (sort-by :where (vals graph))]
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

;; Touches overlap detection and parallel wave planning (`plans ready`)

(defn normalize-touch [s]
  (let [trimmed (str/trim (str s))]
    (if (and (> (count trimmed) 1) (str/ends-with? trimmed "/"))
      (subs trimmed 0 (dec (count trimmed)))
      trimmed)))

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

(defn touches-overlap?
  "Return true when two `touches` patterns/paths could modify overlapping files."
  [raw-a raw-b]
  (let [a (normalize-touch raw-a)
        b (normalize-touch raw-b)
        ga (glob-prefix a)
        gb (glob-prefix b)]
    (cond
      (or (str/blank? a) (str/blank? b)) false
      (= a b) true
      (and (nil? ga) (nil? gb)) (path-prefix-match? a b)
      (and ga (nil? gb)) (or (str/blank? ga) (path-prefix-match? ga b))
      (and (nil? ga) gb) (or (str/blank? gb) (path-prefix-match? a gb))
      :else (or (str/blank? ga) (str/blank? gb) (path-prefix-match? ga gb)))))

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

(defn plan-ready-waves
  "Check ready nodes against `in-progress` nodes and partition non-colliding ready nodes into parallel waves."
  ([graph] (plan-ready-waves graph nil))
  ([graph plan-filter]
   (let [candidates (ready-nodes graph plan-filter)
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
      :conflicts conflicts})))

(defn display-id
  "Format node ID for CLI output: short slug when `plan-filter` is set, canonical `plan/slug` otherwise."
  [node plan-filter]
  (if plan-filter (:slug node) (:id node)))

(defn ready-json-data [graph plan-filter]
  (let [{:keys [waves conflicts]} (plan-ready-waves graph plan-filter)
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
                      conflicts)}))

(defn format-ready-report [graph plan-filter]
  (let [{:keys [waves conflicts]} (plan-ready-waves graph plan-filter)]
    (if (and (empty? waves) (empty? conflicts))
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
                                  conflicts))))]
        (str (str/join "\n\n" (cond-> (vec wave-blocks)
                                conflict-block (conj conflict-block)))
             "\n")))))

;; Hierarchical status output (`plans status`)

(defn sort-key
  "Order leading-index names (`01 ...`) numerically before unindexed names, then alphabetically."
  [name]
  (if-let [[_ num rest-name] (re-matches index-prefix-re name)]
    [0 (Long/parseLong num) (str/lower-case rest-name)]
    [1 0 (str/lower-case name)]))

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

(defn node-status-badge [node graph stale-map]
  (let [st (node-state node)
        waiting (mapv #(format-ref (:plan node) %) (waiting-on node graph))
        goal? (not (actionable-node? node))
        stale (get stale-map (:id node))
        stale-suffix (when (and stale (seq (:commits stale)))
                       (str ", ⚠️ stale (" (count (:commits stale)) ")"))
        [icon detail]
        (if goal?
          (case st
            "implemented" ["✅ 🎯" "goal, implemented"]
            "in-progress" ["🔨 🎯" "goal, in-progress"]
            "approved" (if (empty? waiting)
                         ["🎯" "goal, approved"]
                         ["⏳ 🎯" (str "goal, waiting on " (str/join ", " waiting))])
            "proposed" ["🎯" (if (seq waiting)
                               (str "goal, proposed, needs " (str/join ", " waiting))
                               "goal, proposed")]
            "dropped" ["➖ 🎯" "goal, dropped"]
            ["🎯" st])
          (case st
            "implemented" ["✅" "implemented"]
            "in-progress" ["🔨" "in-progress"]
            "approved" (if (empty? waiting)
                         ["🟢" "ready"]
                         ["⏳" (str "blocked on " (str/join ", " waiting))])
            "proposed" ["📝" (if (seq waiting)
                               (str "proposed, needs " (str/join ", " waiting))
                               "proposed")]
            "dropped" ["➖" "dropped"]
            ["➖" st]))]
    [icon (str detail stale-suffix)]))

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
     :blocked blocked-count
     :in_progress in-progress-count
     :proposed proposed-count
     :implemented implemented-count
     :dropped dropped-count}))

(defn format-totals-line [{:keys [total open ready blocked in_progress proposed implemented dropped]}]
  (str "Total: " total
       " | open: " open
       " (ready: " ready
       ", blocked: " blocked
       ", in-progress: " in_progress
       ", proposed: " proposed ")"
       " | implemented: " implemented
       " | dropped: " dropped))

(defn render-tree-entries [base-dir nodes graph stale-map open-only? prefix]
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
                  (let [[icon detail] (node-status-badge n graph stale-map)]
                    [(str prefix branch icon " " (node-title n) " `" (:slug n) "` [" detail "]")])
                  (let [subdir (str base-dir "/" (:name entry))
                        header (str prefix branch (:label entry) "/ (" (group-status-badge (:descendants entry)) ")")]
                    (cons header
                          (render-tree-entries subdir (:descendants entry) graph stale-map open-only? child-prefix))))))
            (range cnt)
            filtered)))

(defn status-json-data [graph {:keys [plan-filter open-only? stale-map]}]
  (let [nodes (select-nodes graph plan-filter)
        visible (if open-only? (filterv open-node? nodes) nodes)
        totals (status-totals nodes graph)]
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
                               :waiting_on (mapv #(format-ref (:plan n) %) waiting)
                               :touches (node-touches n)}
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
        totals-line (when (seq selected-nodes)
                      (format-totals-line (status-totals selected-nodes graph)))
        blocks (keep (fn [p]
                       (let [pnodes (get by-plan p)
                             visible (if open-only? (filter open-node? pnodes) pnodes)]
                         (when (seq visible)
                           (let [header (str p "/ (" (group-status-badge pnodes) ")")
                                 lines (render-tree-entries p pnodes graph stale-map open-only? "")]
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

(defn graph-report
  "Generate a quoted Mermaid or DOT DAG from `needs` and directory subgraphs."
  [graph {:keys [plan-filter format]}]
  (let [nodes (select-nodes graph plan-filter)
        node-set (set (map :id nodes))
        by-plan (group-by :plan nodes)
        plans (sort (keys by-plan))
        edges (for [n (sort-by :id nodes)
                    dep-id (resolved-links n "needs")
                    :when (contains? node-set dep-id)]
                [dep-id (:id n)])]
    (case format
      "dot"
      (let [body-lines (mapcat (fn [p]
                                 (if (= 1 (count plans))
                                   (render-dot-tree p (get by-plan p) "  ")
                                   (concat [(str "  subgraph " (safe-id "cluster" p) " {")
                                            (str "    label=\"" (escape-dot-label p) "\";")]
                                           (render-dot-tree p (get by-plan p) "    ")
                                           ["  }"])))
                               plans)
            edge-lines (map (fn [[from to]]
                              (str "  \"" (escape-dot-label from) "\" -> \"" (escape-dot-label to) "\";"))
                            edges)]
        (str (str/join "\n" (concat ["digraph plans {" "  rankdir=TB;"] body-lines edge-lines ["}"])) "\n"))

      ;; default: mermaid
      (let [body-lines (mapcat (fn [p]
                                 (if (= 1 (count plans))
                                   (render-mermaid-tree p (get by-plan p) "  ")
                                   (concat [(str "  subgraph " (safe-id "sg" p) "[\"" (escape-mermaid-label p) "\"]")]
                                           (render-mermaid-tree p (get by-plan p) "    ")
                                           ["  end"])))
                               plans)
            edge-lines (map (fn [[from to]]
                              (str "  " (safe-id "n" from) " --> " (safe-id "n" to)))
                            edges)]
        (str (str/join "\n" (concat ["flowchart TD"] body-lines edge-lines)) "\n")))))

;; CLI argument parsing with babashka.cli

(def cli-spec
  {:plans  {:coerce :string
            :desc "Root directory of the plan graph"}
   :open   {:coerce :boolean
            :default false
            :desc "Show only open nodes (status command)"}
   :stale  {:coerce :boolean
            :default false
            :desc "Check git history for stale observed-commit snapshots (check, status)"}
   :json   {:coerce :boolean
            :default false
            :desc "Emit structured JSON output (check, ready, status)"}
   :format {:coerce :string
            :desc "Graph output format: mermaid or dot (graph command)"}
   :help   {:alias :h
            :coerce :boolean
            :desc "Show usage help"}})

(defn extract-dir-args
  "Extract repeatable `-C <dir>` (or `-C<dir>`) flags from `argv`, returning `{:dirs [...] :rest [...]}` or `{:error ...}`."
  [argv]
  (loop [xs (vec argv)
         dirs []
         rest-args []]
    (if (empty? xs)
      {:dirs dirs :rest rest-args}
      (let [arg (first xs)
            tail (subvec xs 1)]
        (cond
          (= "--" arg)
          {:dirs dirs :rest (into rest-args xs)}

          (= "-C" arg)
          (if (empty? tail)
            {:error "-C requires a directory argument"}
            (let [d (first tail)]
              (if (str/blank? d)
                {:error "-C requires a directory argument"}
                (recur (subvec tail 1) (conj dirs d) rest-args))))

          (and (str/starts-with? arg "-C") (> (count arg) 2))
          (let [d (subs arg 2)]
            (if (str/blank? d)
              {:error "-C requires a directory argument"}
              (recur tail (conj dirs d) rest-args)))

          :else
          (recur tail dirs (conj rest-args arg)))))))

(defn parse-args
  "Parse CLI arguments using `babashka.cli` into an options map or `{:error ...}`."
  [argv]
  (let [{:keys [dirs rest error]} (extract-dir-args argv)]
    (if error
      {:error error}
      (try
        (let [{:keys [opts args]} (cli/parse-args rest {:spec cli-spec :restrict true})
              [cmd plan-filter & extra] args
              fmt (:format opts)]
          (cond
            (:help opts)
            {:help true}

            (nil? cmd)
            {:error usage-line}

            (not (contains? #{"check" "ready" "status" "graph"} cmd))
            {:error (str "unknown command: " cmd)}

            (seq extra)
            {:error (str "unexpected argument: " (first extra))}

            (and (:open opts) (not= "status" cmd))
            {:error "--open is only valid with status"}

            (and (:stale opts) (not (contains? #{"check" "status"} cmd)))
            {:error "--stale is only valid with check or status"}

            (and (:json opts) (not (contains? #{"check" "ready" "status"} cmd)))
            {:error "--json is only valid with check, ready, or status"}

            (and fmt (not= "graph" cmd))
            {:error "--format is only valid with graph"}

            (and fmt (not (contains? #{"mermaid" "dot"} fmt)))
            {:error (str "--format must be mermaid or dot, got: " fmt)}

            (and (contains? opts :plans) (str/blank? (:plans opts)))
            {:error "--plans requires a directory argument"}

            :else
            {:command cmd
             :plan-filter plan-filter
             :open-only? (boolean (:open opts))
             :stale? (boolean (:stale opts))
             :json? (boolean (:json opts))
             :format (or fmt "mermaid")
             :plans (:plans opts)
             :dirs dirs}))
        (catch clojure.lang.ExceptionInfo e
          {:error (ex-message e)})))))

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
      :matched-plans (count matched)})))

(defn check-node-staleness
  "Run `git log --oneline <observed-commit>..HEAD -- <touches...>` for a node."
  [repo-dir node]
  (let [sha (get-in node [:meta "observed-commit"])
        touches (node-touches node)]
    (when (and (non-blank-string? sha) (seq touches))
      (let [cmd (into ["git" "-C" (str repo-dir) "log" "--oneline" (str sha "..HEAD") "--"] touches)
            res (apply p/shell {:out :string :err :string :continue true} cmd)]
        (if (zero? (:exit res))
          (let [commits (->> (str/split-lines (or (:out res) ""))
                             (remove str/blank?)
                             vec)]
            (when (seq commits)
              {:observed-commit sha :commits commits}))
          {:observed-commit sha :error (str/trim (or (:err res) "git log failed"))})))))

(defn compute-staleness
  "Compute `{node-id stale-info}` for all selected nodes when `--stale` is requested."
  ([root graph plan-filter]
   (compute-staleness root graph plan-filter nil))
  ([root graph plan-filter working-dir]
   (let [repo-dir (if working-dir
                    (fs/canonicalize working-dir)
                    (or (fs/parent (fs/canonicalize root)) root))
         nodes (select-nodes graph plan-filter)]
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

(defn -main [& argv]
  (let [parsed (parse-args argv)]
    (cond
      (:help parsed)
      (do (println usage-line)
          0)

      (:error parsed)
      (do (binding [*out* *err*] (println (str "error: " (:error parsed))))
          2)

      :else
      (let [{working-dir :dir dir-error :error} (resolve-working-dir (:dirs parsed))]
        (if dir-error
          (do (binding [*out* *err*] (println (str "error: " dir-error)))
              2)
          (let [root (resolve-plans-root working-dir (:plans parsed))]
            (if (not (fs/directory? root))
              (do (binding [*out* *err*] (println (str "error: no plan folder at " root)))
                  2)
              (let [{:keys [command plan-filter stale? json?]} parsed
                    raw (read-plan root plan-filter)]
                (if (and plan-filter (zero? (:matched-plans raw)))
                  (do (binding [*out* *err*] (println (str "error: no plan named `" plan-filter "`")))
                      2)
                  (let [[graph all-load-problems] (build raw)
                        load-problems (filter-load-problems all-load-problems plan-filter)
                        errors (into load-problems (check graph plan-filter))
                        stale-map (if stale? (compute-staleness root graph plan-filter working-dir) {})
                        warnings (if stale? (staleness-warnings graph stale-map) [])]
                    (case command
                      "check"
                      (if json?
                        (do (println (json/generate-string {:ok (empty? errors)
                                                            :errors errors
                                                            :warnings warnings}))
                            (if (seq errors) 1 0))
                        (do (binding [*out* *err*]
                              (doseq [e errors]
                                (println (format-problem e)))
                              (doseq [w warnings]
                                (println (str "warning: " (format-problem w)))))
                            (if (seq errors) 1 0)))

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
