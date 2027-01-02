(ns plans-test
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [plans :as plans]))

(defn- with-temp-plan [f]
  (let [tmp (fs/create-temp-dir {:prefix "plans-test-"})
        root (fs/path tmp "plans")]
    (try
      (fs/create-dirs root)
      (f root)
      (finally
        (fs/delete-tree tmp)))))

(defn- write-node
  "Write a v2 plan node. `:title` sets `# Title`, `:sections` defaults to `[\"Desired state\" \"Transition\"]`."
  ([root folder filename meta-map]
   (write-node root folder filename meta-map {}))
  ([root folder filename meta-map {:keys [title sections body]}]
   (let [heading (if (contains? {:title title} :title)
                   (or title (-> filename (str/replace #"^\d+\s+" "") (str/replace "-" " ") str/capitalize))
                   (-> filename (str/replace #"^\d+\s+" "") (str/replace "-" " ") str/capitalize))
         fm-lines (for [[k v] meta-map]
                    (let [kname (str/replace (name k) "_" "-")]
                      (cond
                        (sequential? v) (str kname ": [" (str/join ", " v) "]")
                        (= "observed-commit" kname) (str kname ": \"" v "\"")
                        :else (str kname ": " v))))
         secs (if (some? sections) sections ["Desired state" "Transition"])
         body-text (or body
                       (str (when heading (str "# " heading "\n\n"))
                            (str/join "\n\n" (map #(str "## " % "\n\nDetails.") secs))))
         content (str (str/join "\n" (concat ["---"] fm-lines ["---" "" body-text])) "\n")
         target (fs/path root folder (str filename ".md"))]
     (fs/create-dirs (fs/parent target))
     (spit (str target) content)
     target)))

(defn- write-overview
  "Write a structurally compliant `_0-overview.md` (with lead summary, Non-Goals, Desired state, and Check)."
  ([root folder meta-map]
   (write-overview root folder meta-map {}))
  ([root folder meta-map {:keys [title summary non-goals? check?]
                          :or {title "Plan overview"
                               summary "Summary of the plan."
                               non-goals? true
                               check? true}}]
   (let [body (str "# " title "\n\n"
                   (when summary (str summary "\n\n"))
                   (when non-goals? "## Non-Goals\n\nOut of scope.\n\n")
                   "## Desired state\n\nTarget invariants hold.\n"
                   (when check? "\n### Check\n\nRun verification.\n"))]
     (write-node root folder "_0-overview" meta-map {:body body}))))

(defn- run-cmd
  ([root command] (run-cmd root command nil))
  ([root command extra-args]
   (let [out (java.io.StringWriter.)
         err (java.io.StringWriter.)
         args (concat [command] extra-args ["--plans" (str root)])
         code (binding [*out* out
                        *err* err]
                (apply plans/-main args))]
     [code (str out) (str err)])))

(defn- check-json [root & extra-args]
  (let [[code out err] (run-cmd root "check" (concat extra-args ["--json"]))]
    [code (json/parse-string out true) err]))

(deftest valid-domain-first-graph-checks-clean
  (with-temp-plan
    (fn [root]
      (write-overview root "skills" {:state "approved" :needs ["uniform-skills"]} {:title "Skills plan"})
      (write-node root "skills/01 Core" "01 Skill lists"
                  {:state "implemented" :touches ["skills/"]}
                  {:sections ["Observed state" "Desired state" "Transition"]})
      (write-node root "skills/01 Core" "02 Lock wave"
                  {:state "approved" :needs ["skill-lists"] :touches ["flake.lock"]})
      (write-node root "skills/01 Core" "Uniform skills"
                  {:state "approved" :needs ["skill-lists" "lock-wave"]}
                  {:sections ["Desired state"]})
      (is (= [0 "" ""] (run-cmd root "check")))
      (is (= [0 "" ""] (run-cmd root "check" ["--strict"]))))))

(deftest closed-six-field-schema-rejects-legacy-and-unknown-keys
  (with-temp-plan
    (fn [root]
      (write-node root "p" "legacy-fields"
                  {:state "proposed"
                   :title "Old"
                   :kind "transition"
                   :part-of "x"
                   :observed-at "2026-12-03"
                   :after ["a"]
                   :owner "me"
                   :implemented-by "abc"
                   :cost "low"})
      (write-node root "p" "bad-state" {:state "superseded"})
      (write-node root "p" "bad-sha" {:state "proposed" :observed-commit "xyz123"})
      (write-node root "p" "bad-superseded" {:state "proposed" :superseded-by "good"})
      (write-node root "p" "good" {:state "approved" :observed-commit "3961067"})
      (write-node root "p" "dropped-ok" {:state "dropped" :superseded-by "good"})
      (let [[code _ err] (run-cmd root "check")]
        (is (= 1 code))
        (is (str/includes? err "legacy-fields.md: `title`: disallowed key"))
        (is (str/includes? err "legacy-fields.md: `kind`: disallowed key"))
        (is (str/includes? err "legacy-fields.md: `part-of`: disallowed key"))
        (is (str/includes? err "legacy-fields.md: `observed-at`: disallowed key"))
        (is (str/includes? err "legacy-fields.md: `after`: disallowed key"))
        (is (str/includes? err "legacy-fields.md: `owner`: disallowed key"))
        (is (str/includes? err "legacy-fields.md: `implemented-by`: disallowed key"))
        (is (str/includes? err "legacy-fields.md: `cost`: disallowed key"))
        (is (str/includes? err "bad-state.md: `state`: must be one of proposed, approved, in-progress, implemented, dropped"))
        (is (str/includes? err "bad-sha.md: `observed-commit`: must be a 7-40 character hexadecimal git commit SHA"))
        (is (str/includes? err "bad-superseded.md: `superseded-by` is only valid when `state` is `dropped`"))
        (is (not (str/includes? err "good.md")))
        (is (not (str/includes? err "dropped-ok.md")))))))

(deftest body-requires-h1-title-and-recognized-section
  (with-temp-plan
    (fn [root]
      (write-node root "p" "no-h1" {:state "proposed"}
                  {:body "## Desired state\n\nInvariant.\n"})
      (write-node root "p" "no-section" {:state "proposed"}
                  {:body "# Just a title\n\n## Notes\n\nNo standard section.\n"})
      (write-node root "p" "fenced-only" {:state "proposed"}
                  {:body "# Fenced\n\n```markdown\n## Desired state\n```\n"})
      (write-node root "p" "ok-observed" {:state "proposed"}
                  {:sections ["Observed state"]})
      (let [[code _ err] (run-cmd root "check")]
        (is (= 1 code))
        (is (str/includes? err "no-h1.md: missing `# Title` heading"))
        (is (str/includes? err "no-section.md: must contain at least one of `## Observed state`, `## Desired state`, or `## Transition`"))
        (is (str/includes? err "fenced-only.md: must contain at least one of `## Observed state`, `## Desired state`, or `## Transition`"))
        (is (not (str/includes? err "ok-observed.md")))))))

(deftest plan-scoped-ids-allow-same-slug-across-plans-and-cross-plan-refs
  (with-temp-plan
    (fn [root]
      (write-node root "plan-a" "01 Setup" {:state "implemented"})
      (write-node root "plan-b" "01 Setup" {:state "approved" :needs ["plan-a/setup"]})
      (write-node root "plan-b" "02 Follow up" {:state "approved" :needs ["setup"]})
      (let [[code parsed err] (check-json root)]
        (is (= 0 code))
        (is (= "" err))
        (is (true? (:ok parsed)))
        (is (empty? (:errors parsed))))
      (let [[code parsed err] (check-json root "plan-b")]
        (is (= 0 code))
        (is (= "" err))
        (is (true? (:ok parsed)))
        (is (empty? (:errors parsed))))))
  (with-temp-plan
    (fn [root]
      (write-node root "plan-a/sub1" "01 Same" {:state "proposed"})
      (write-node root "plan-a/sub2" "02 Same" {:state "proposed"})
      (let [[code _ err] (run-cmd root "check")]
        (is (= 1 code))
        (is (str/includes? err "id `same` is also"))))))

(deftest lifecycle-invariants-enforced
  (with-temp-plan
    (fn [root]
      (write-node root "p" "open-dep" {:state "approved"})
      (write-node root "p" "dropped-dep" {:state "dropped"})
      (write-node root "p" "bad-done" {:state "implemented" :needs ["open-dep"]})
      (write-node root "p" "bad-done-dropped" {:state "implemented" :needs ["dropped-dep"]})
      (write-node root "p" "bad-open-dropped" {:state "approved" :needs ["dropped-dep"]})
      (write-node root "p" "dropped-needs-open" {:state "dropped" :needs ["open-dep"]})
      (let [[code _ err] (run-cmd root "check")]
        (is (= 1 code))
        (is (str/includes? err "bad-done.md: `implemented` node cannot need `open-dep` (state: `approved`)"))
        (is (str/includes? err "bad-done-dropped.md: `implemented` node cannot need `dropped-dep` (state: `dropped`)"))
        (is (str/includes? err "bad-open-dropped.md: open node (`approved`) cannot need dropped node `dropped-dep`"))
        (is (not (str/includes? err "dropped-needs-open.md")))))))

(deftest check-json-emits-structured-diagnostics
  (with-temp-plan
    (fn [root]
      (write-node root "p" "broken" {:state "approved" :needs ["missing"]})
      (let [[code out err] (run-cmd root "check" ["--json"])
            parsed (json/parse-string out true)]
        (is (= 1 code))
        (is (= "" err))
        (is (false? (:ok parsed)))
        (is (= 1 (count (:errors parsed))))
        (is (= "missing-link" (:code (first (:errors parsed)))))
        (is (= "p/broken.md" (:where (first (:errors parsed)))))))))

(deftest stale-detection-checks-git-history-against-touches
  (let [tmp (fs/create-temp-dir {:prefix "plans-stale-test-"})
        plans-dir (fs/path tmp "plans")]
    (try
      (p/shell {:dir (str tmp) :out :string :err :string} "git" "init" "-q")
      (p/shell {:dir (str tmp) :out :string :err :string} "git" "config" "user.email" "test@example.com")
      (p/shell {:dir (str tmp) :out :string :err :string} "git" "config" "user.name" "Test")
      (spit (str (fs/path tmp "tracked.txt")) "v1\n")
      (spit (str (fs/path tmp "untouched.txt")) "v1\n")
      (p/shell {:dir (str tmp) :out :string :err :string} "git" "add" "tracked.txt" "untouched.txt")
      (p/shell {:dir (str tmp) :out :string :err :string} "git" "commit" "-q" "-m" "initial")
      (let [sha (str/trim (:out (p/shell {:dir (str tmp) :out :string} "git" "rev-parse" "--short" "HEAD")))]
        (spit (str (fs/path tmp "tracked.txt")) "v2\n")
        (p/shell {:dir (str tmp) :out :string :err :string} "git" "add" "tracked.txt")
        (p/shell {:dir (str tmp) :out :string :err :string} "git" "commit" "-q" "-m" "modify tracked")
        (write-overview plans-dir "p" {:state "approved" :needs ["stale-node" "fresh-node"]}
                        {:title "Stale plan"})
        (write-node plans-dir "p" "stale-node"
                    {:state "approved" :observed-commit sha :touches ["tracked.txt"]}
                    {:sections ["Observed state" "Desired state" "Transition"]})
        (write-node plans-dir "p" "fresh-node"
                    {:state "approved" :observed-commit sha :touches ["untouched.txt"]}
                    {:sections ["Observed state" "Desired state" "Transition"]})
        ;; Without --stale: clean
        (is (= [0 "" ""] (run-cmd plans-dir "check")))
        ;; With --stale: warning on stale-node, exit 0
        (let [[code out err] (run-cmd plans-dir "check" ["--stale"])]
          (is (= 0 code))
          (is (= "" out))
          (is (str/includes? err "warning: p/stale-node.md:"))
          (is (not (str/includes? err "fresh-node.md"))))
        ;; With --stale --json
        (let [[code out _] (run-cmd plans-dir "check" ["--stale" "--json"])
              parsed (json/parse-string out true)]
          (is (= 0 code))
          (is (true? (:ok parsed)))
          (is (= 1 (count (:warnings parsed))))
          (is (= "stale" (:code (first (:warnings parsed))))))
        ;; Status --stale shows indicator
        (let [[code out _] (run-cmd plans-dir "status" ["--stale"])]
          (is (= 0 code))
          (is (str/includes? out "⚠️ stale (1)"))))
      (finally
        (fs/delete-tree tmp)))))

(deftest ready-validates-first-filters-transitions-and-groups-parallel-waves
  (with-temp-plan
    (fn [root]
      ;; Invalid graph emits nothing to stdout on ready
      (write-node root "p" "bad" {:state "approved" :needs ["nowhere"]})
      (let [[code out err] (run-cmd root "ready")]
        (is (= 1 code))
        (is (= "" out))
        (is (str/includes? err "which has no node")))))
  (with-temp-plan
    (fn [root]
      (write-node root "p" "done" {:state "implemented"})
      (write-node root "p" "active" {:state "in-progress" :touches ["src/auth/"]})
      (write-node root "p" "goal-only" {:state "approved" :needs ["done"]}
                  {:sections ["Desired state"]})
      (write-node root "p" "t1" {:state "approved" :needs ["done"] :touches ["src/api/"]})
      (write-node root "p" "t2" {:state "approved" :needs ["done"] :touches ["src/ui/"]})
      (write-node root "p" "t3" {:state "approved" :needs ["done"] :touches ["src/api/routes.clj"]})
      (write-node root "p" "t4-conflict-ip" {:state "approved" :needs ["done"] :touches ["src/auth/login.clj"]})
      (let [[code out err] (run-cmd root "ready" ["p" "--json"])
            parsed (json/parse-string out true)]
        (is (= 0 code))
        (is (= "" err))
        ;; goal-only is excluded from waves/conflicts and surfaced in closeable-goals
        (is (= [["t1" "t2"] ["t3"]]
               (mapv #(mapv :slug %) (:waves parsed))))
        (is (= ["t4-conflict-ip"]
               (mapv :slug (:conflicts parsed))))
        (is (= ["goal-only"]
               (mapv :slug (:closeable-goals parsed)))))
      (let [[code out _] (run-cmd root "ready" ["p"])]
        (is (= 0 code))
        (is (str/includes? out "Wave 1 (parallel):"))
        (is (str/includes? out "Wave 2 (parallel):"))
        (is (str/includes? out "Conflicting with in-progress:"))
        (is (str/includes? out "Ready to close (goals):\n  goal-only — Goal only"))))))

(deftest dependency-graph-cycles-and-transitive-queries
  (with-temp-plan
    (fn [root]
      (write-node root "p" "a" {:state "implemented"})
      (write-node root "p" "b" {:state "approved" :needs ["a"]})
      (write-node root "p" "c" {:state "approved" :needs ["b"]})
      (write-node root "p" "d" {:state "approved" :needs ["c"]})
      (let [[graph load-probs] (plans/build (plans/read-plan root))]
        (is (empty? load-probs))
        (is (empty? (plans/check graph)))
        (is (= #{"p/a" "p/b" "p/c"} (plans/transitive-needs graph "p/d")))
        (is (= #{"p/b" "p/c" "p/d"} (plans/transitive-dependents graph "p/a")))
        (is (= ["p/a" "p/b" "p/c" "p/d"] (plans/topo-sort-nodes graph))))))
  (with-temp-plan
    (fn [root]
      (write-node root "p" "x" {:state "approved" :needs ["y"]})
      (write-node root "p" "y" {:state "approved" :needs ["z"]})
      (write-node root "p" "z" {:state "approved" :needs ["x"]})
      (let [[code _ err] (run-cmd root "check")]
        (is (= 1 code))
        (is (str/includes? err "`needs` cycle:"))
        (is (str/includes? err "x"))
        (is (str/includes? err "y"))
        (is (str/includes? err "z"))))))

(deftest status-renders-totals-goal-badges-and-rollups
  (with-temp-plan
    (fn [root]
      (write-node root "overhaul/01 Leaf repos" "01 First" {:state "implemented"})
      (write-node root "overhaul/01 Leaf repos" "02 Second" {:state "approved" :needs ["first"]})
      (write-node root "overhaul/02 Downstream" "01 Third" {:state "approved" :needs ["second"]})
      (write-node root "overhaul" "Big goal" {:state "proposed" :needs ["first" "second" "third"]}
                  {:sections ["Desired state"]})
      ;; Another broken plan doesn't block checking `overhaul` directly.
      (write-node root "broken" "bad" {:state "bogus"})
      (let [[code parsed err] (check-json root "overhaul")]
        (is (= 0 code))
        (is (= "" err))
        (is (true? (:ok parsed)))
        (is (empty? (:errors parsed))))
      (is (= 1 (first (run-cmd root "check"))))
      (let [[code out err] (run-cmd root "status" ["overhaul"])]
        (is (= 0 code))
        (is (= "" err))
        (is (str/starts-with? out "Total: 4 | open: 3 (ready: 1, blocked: 1, in-progress: 0, proposed: 1) | implemented: 1 | dropped: 0"))
        (is (str/includes? out "overhaul/ (🟡 1/4 done)"))
        (is (str/includes? out "01 Leaf repos/ (🟡 1/2 done)"))
        (is (str/includes? out "✅ First `first` [implemented]"))
        (is (str/includes? out "🟢 Second `second` [ready]"))
        (is (str/includes? out "⏳ Third `third` [blocked on second]"))
        (is (str/includes? out "🎯 Big goal `big-goal` [goal, proposed, needs second, third]")))
      (let [[code out _] (run-cmd root "status" ["overhaul" "--open"])]
        (is (= 0 code))
        (is (not (str/includes? out "`first`")))
        (is (str/includes? out "`second`"))))))

(deftest graph-exports-quoted-mermaid-and-dot-with-subgraphs
  (with-temp-plan
    (fn [root]
      (write-node root "demo/01 Core" "01 Base" {:state "implemented"}
                  {:title "Base (v1)"})
      (write-node root "demo/02 Next" "01 Follow" {:state "approved" :needs ["base"]}
                  {:title "Follow \"up\""})
      (let [[code out err] (run-cmd root "graph" ["demo"])]
        (is (= 0 code))
        (is (= "" err))
        (is (str/starts-with? out "flowchart TD\n"))
        (is (str/includes? out "subgraph sg_demo_01_core[\"01 Core\"]"))
        (is (str/includes? out "n_demo_base[\"Base (v1)\"]"))
        (is (str/includes? out "n_demo_follow[\"Follow 'up'\"]"))
        (is (str/includes? out "n_demo_base --> n_demo_follow")))
      (let [[code out err] (run-cmd root "graph" ["demo" "--format" "dot"])]
        (is (= 0 code))
        (is (= "" err))
        (is (str/starts-with? out "digraph plans {\n"))
        (is (str/includes? out "subgraph cluster_demo_01_core {"))
        (is (str/includes? out "\"demo/base\" -> \"demo/follow\";"))))))

(deftest directories-first-guard-flags-mixed-indexed-files-and-dirs
  (with-temp-plan
    (fn [root]
      (write-node root "mixed" "00 Overview" {:state "proposed"} {:sections ["Desired state"]})
      (write-node root "mixed/01 Work" "01 Step" {:state "proposed"})
      (let [[code _ err] (run-cmd root "check")]
        (is (= 1 code))
        (is (str/includes? err "mixed/00 Overview.md: numbered file `00 Overview.md` sits beside numbered sibling directory `01 Work/`")))))
  (with-temp-plan
    (fn [root]
      (write-node root "ok" "Overview" {:state "proposed"} {:sections ["Desired state"]})
      (write-node root "ok/01 Work" "01 Step" {:state "proposed"})
      (let [[code parsed err] (check-json root)]
        (is (= 0 code))
        (is (= "" err))
        (is (true? (:ok parsed)))
        (is (empty? (:errors parsed)))))))

(deftest stray-nodes-and-yaml-errors-reported
  (with-temp-plan
    (fn [root]
      (spit (str (fs/path root "stray.md")) "---\nstate: proposed\n---\n\n# Stray\n\n## Desired state\n")
      (is (str/includes? (nth (run-cmd root "check") 2) "stray.md: a node goes in a plan folder"))))
  (with-temp-plan
    (fn [root]
      (fs/create-dirs (fs/path root "p"))
      (spit (str (fs/path root "p" "x.md")) "---\n- state\n---\n")
      (is (str/includes? (nth (run-cmd root "check") 2) "p/x.md: frontmatter isn't `key: value` pairs")))))

(deftest space-separated-and-explicit-id-override
  (is (= "format-and-cli" (plans/derive-id "01 Format and CLI")))
  (is (= "format-and-cli" (plans/derive-id "Format and CLI")))
  (with-temp-plan
    (fn [root]
      (write-node root "p" "01 Readable name" {:id "custom-stable-id" :state "approved"})
      (write-node root "p" "02 Dependent" {:state "approved" :needs ["custom-stable-id"]})
      (let [[code parsed err] (check-json root)]
        (is (= 0 code))
        (is (= "" err))
        (is (true? (:ok parsed)))
        (is (empty? (:errors parsed))))
      (let [[code out _] (run-cmd root "ready" ["p"])]
        (is (= 0 code))
        (is (str/includes? out "custom-stable-id"))))))

(deftest cli-arg-parsing-defaults-and-errors
  (is (= {:command "check" :plan-filter nil :open-only? false :stale? false :strict? false :json? false :format "mermaid" :level "leaf" :direction "TD" :plans nil :dirs []}
         (plans/parse-args ["check"])))
  (is (= {:command "check" :plan-filter "p" :open-only? false :stale? true :strict? true :json? true :format "mermaid" :level "leaf" :direction "TD" :plans nil :dirs []}
         (plans/parse-args ["check" "p" "--stale" "--strict" "--json"])))
  (is (= {:command "status" :plan-filter "my-plan" :open-only? true :stale? true :strict? false :json? true :format "mermaid" :level "leaf" :direction "TD" :plans "custom/plans" :dirs []}
         (plans/parse-args ["status" "my-plan" "--open" "--stale" "--json" "--plans" "custom/plans"])))
  (is (= {:command "graph" :plan-filter "my-plan" :open-only? true :stale? false :strict? false :json? false :format "dot" :level "domain" :direction "LR" :plans nil :dirs []}
         (plans/parse-args ["graph" "my-plan" "--format" "dot" "--level" "domain" "--direction" "LR" "--open"])))
  (is (= {:command "check" :plan-filter nil :open-only? false :stale? false :strict? false :json? false :format "mermaid" :level "leaf" :direction "TD" :plans nil :dirs ["/tmp/repo"]}
         (plans/parse-args ["-C" "/tmp/repo" "check"])))
  (is (= {:command "ready" :plan-filter "p" :open-only? false :stale? false :strict? false :json? true :format "mermaid" :level "leaf" :direction "TD" :plans "agents/plans" :dirs ["/tmp/a" "sub"]}
         (plans/parse-args ["-C" "/tmp/a" "-Csub" "ready" "p" "--plans" "agents/plans" "--json"])))
  (is (= {:command "status" :plan-filter nil :open-only? false :stale? false :strict? false :json? false :format "mermaid" :level "leaf" :direction "TD" :plans nil :dirs ["/tmp/repo"]}
         (plans/parse-args ["status" "-C" "/tmp/repo"])))
  (is (= {:command "graph" :plan-filter "my-plan" :open-only? true :stale? false :strict? false :json? false :format "dot" :level "domain" :direction "LR" :plans nil :dirs []}
         (plans/parse-args ["graph" "my-plan" "--format=dot" "--level=domain" "--direction=LR" "--open"])))
  (is (= {:command "status" :plan-filter nil :open-only? false :stale? false :strict? false :json? false :format "mermaid" :level "leaf" :direction "TD" :plans "custom/plans" :dirs ["/tmp/repo"]}
         (plans/parse-args ["status" "-C" "/tmp/repo" "--plans=custom/plans"])))
  (is (:help (plans/parse-args ["--help"])))
  (is (:help (plans/parse-args ["-h"])))
  (is (:help (plans/parse-args ["-C" "/tmp/repo" "--help"])))
  (is (:error (plans/parse-args ["-C"])))
  (is (:error (plans/parse-args ["check" "-C"])))
  (is (:error (plans/parse-args ["-C" "" "check"])))
  (is (:error (plans/parse-args ["check" "--plans" ""])))
  (is (:error (plans/parse-args ["unknown"])))
  (is (:error (plans/parse-args ["check" "--open"])))
  (is (:error (plans/parse-args ["ready" "--open"])))
  (is (:error (plans/parse-args ["ready" "--stale"])))
  (is (:error (plans/parse-args ["status" "--strict"])))
  (is (:error (plans/parse-args ["graph" "--json"])))
  (is (:error (plans/parse-args ["graph" "--format" "svg"])))
  (is (:error (plans/parse-args ["status" "--level" "domain"])))
  (is (:error (plans/parse-args ["graph" "--level" "invalid"])))
  (is (:error (plans/parse-args ["status" "--direction" "LR"])))
  (is (:error (plans/parse-args ["graph" "--direction" "RL"])))
  (is (:error (plans/parse-args ["check" "--bogus"])))
  (let [err (java.io.StringWriter.)
        code (binding [*err* err]
               (plans/-main "check" "--bogus"))]
    (is (= 2 code))
    (is (str/includes? (str err) "error:"))))

(deftest plan-root-preferences-resolution
  (is (= "agents/plans"
         (plans/parse-plan-root-preference "# Preferences\n\n- Plan root: `agents/plans/`\n")))
  (is (= "docs/plans"
         (plans/parse-plan-root-preference "plan root: ./docs/plans\n")))
  (is (nil? (plans/parse-plan-root-preference "# No plan root here\n")))
  (let [tmp (fs/canonicalize (fs/create-temp-dir {:prefix "plans-prefs-test-"}))]
    (try
      (let [prefs (fs/path tmp ".agents/skills/software-design-declarative-plan-graph.preferences.md")
            node (fs/path tmp "agents/plans/alpha/01 step.md")]
        (fs/create-dirs (fs/parent prefs))
        (fs/create-dirs (fs/parent node))
        (spit (str prefs) "- Plan root: `agents/plans`\n")
        (spit (str node) "---\nstate: proposed\n---\n\n# Step\n\n## Desired state\n\nDone.\n\n## Transition\n\nDo it.\n")
        (let [out (java.io.StringWriter.)
              code (binding [*out* out]
                     (plans/-main "-C" (str tmp) "status"))]
          (is (= 0 code))
          (is (str/includes? (str out) "alpha")))
        (let [out (java.io.StringWriter.)
              err (java.io.StringWriter.)
              code (binding [*out* out
                             *err* err]
                     (plans/-main "-C" (str tmp) "check" "--plans" "agents/plans"))]
          (is (= 0 code))))
      (finally
        (fs/delete-tree tmp)))))

(deftest non-node-exemptions-and-reserved-doc-frontmatter-guard
  (with-temp-plan
    (fn [root]
      ;; Portfolio README, plan decisions, and _data / data subtrees need no frontmatter.
      (spit (str (fs/path root "README.md")) "# Plans\n\nPortfolio overview.\n")
      (fs/create-dirs (fs/path root "p" "_data" "nested"))
      (fs/create-dirs (fs/path root "p" "01 Domain" "data"))
      (spit (str (fs/path root "p" "_1-decisions.md")) "# Decisions\n\nAlternatives considered.\n")
      (spit (str (fs/path root "p" "01 Domain" "_2-Decisions.md")) "# Domain decisions\n\nTrade-offs.\n")
      (spit (str (fs/path root "p" "_data" "inventory.md")) "Raw snapshot with no frontmatter.\n")
      (spit (str (fs/path root "p" "_data" "nested" "fixture.md")) "---\nstate: proposed\n---\n# Fixture\n")
      (spit (str (fs/path root "p" "01 Domain" "data" "legacy.md")) "Legacy raw data.\n")
      ;; Frontmatter without `state:` in a reserved doc is allowed.
      (spit (str (fs/path root "p" "readme.md")) "---\ntitle: Notes\n---\n\n# Notes\n")
      (write-node root "p/01 Domain" "01 Step" {:state "approved"})
      (let [[code parsed err] (check-json root)
            warn-by-where (into {} (map (juxt :where :code)) (:warnings parsed))]
        (is (= 0 code))
        (is (= "" err))
        (is (true? (:ok parsed)))
        (is (empty? (:errors parsed)))
        (is (= "legacy-alias" (get warn-by-where "p/01 Domain/_2-Decisions.md")))
        (is (= "legacy-alias" (get warn-by-where "p/01 Domain/data/"))))))
  (with-temp-plan
    (fn [root]
      ;; `state:` in README.md or _1-decisions.md is flagged as reserved-doc-frontmatter.
      (spit (str (fs/path root "README.md")) "---\nstate: proposed\n---\n\n# Root\n")
      (fs/create-dirs (fs/path root "p"))
      (spit (str (fs/path root "p" "_1-decisions.md")) "---\nstate: approved\n---\n\n# Decisions\n")
      (spit (str (fs/path root "p" "readme.md")) "---\nstate: implemented\n---\n\n# Plan readme\n")
      (write-node root "p" "01 Step" {:state "approved"})
      (let [[code out err] (run-cmd root "check" ["--json"])
            parsed (json/parse-string out true)
            by-where (into {} (map (juxt :where :code)) (:errors parsed))]
        (is (= 1 code))
        (is (= "" err))
        (is (= "reserved-doc-frontmatter" (get by-where "README.md")))
        (is (= "reserved-doc-frontmatter" (get by-where "p/_1-decisions.md")))
        (is (= "reserved-doc-frontmatter" (get by-where "p/readme.md")))))))

(deftest fractal-overview-and-goal-slug-derivation
  (is (= "goal" (plans/derive-node-slug "p/_0-overview.md" "_0-overview")))
  (is (= "goal" (plans/derive-node-slug "p/goal.md" "goal")))
  (is (= "goal" (plans/derive-node-slug "p/Goal.md" "Goal")))
  (is (= "core-goal" (plans/derive-node-slug "p/core/_0-overview.md" "_0-overview")))
  (is (= "standalone-plans-cli-goal"
         (plans/derive-node-slug "p/01 Standalone plans CLI/_0-overview.md" "_0-overview")))
  (is (= "a-b-goal" (plans/derive-node-slug "p/a/b/_0-overview.md" "_0-overview")))
  (is (= "core-goal" (plans/derive-node-slug "p/01 Core/goal.md" "goal")))
  (with-temp-plan
    (fn [root]
      ;; Fractal L1 + L2 _0-overview.md nodes alongside numbered sibling dirs pass index-order and wire cleanly.
      (write-node root "p" "_0-overview"
                  {:state "approved" :needs ["standalone-plans-cli-goal" "a-b-goal" "custom-domain-goal"]}
                  {:title "Plan goal" :sections ["Desired state"]})
      (write-node root "p/01 Standalone plans CLI" "_0-overview"
                  {:state "approved" :needs ["step-one"]}
                  {:title "CLI domain goal" :sections ["Desired state"]})
      (write-node root "p/01 Standalone plans CLI" "01 Step one"
                  {:state "approved"})
      (write-node root "p/a/b" "_0-overview"
                  {:state "approved" :needs ["nested-leaf"]}
                  {:title "Nested goal" :sections ["Desired state"]})
      (write-node root "p/a/b" "01 Nested leaf"
                  {:state "approved"})
      (write-node root "p/02 Override" "_0-overview"
                  {:id "custom-domain-goal" :state "implemented"}
                  {:title "Override goal" :sections ["Desired state"]})
      (let [[code parsed err] (check-json root)]
        (is (= 0 code))
        (is (= "" err))
        (is (true? (:ok parsed)))
        (is (empty? (:errors parsed))))
      (let [[graph load-probs] (plans/build (plans/read-plan root))]
        (is (empty? load-probs))
        (is (contains? graph "p/goal"))
        (is (contains? graph "p/standalone-plans-cli-goal"))
        (is (contains? graph "p/a-b-goal"))
        (is (contains? graph "p/custom-domain-goal"))))))

(deftest pure-goal-invariants-enforced-on-overview-and-goal-files
  (with-temp-plan
    (fn [root]
      (write-node root "p" "_0-overview"
                  {:state "approved"}
                  {:title "Valid overview" :sections ["Observed state" "Desired state"]})
      (write-node root "p/01 Has transition" "_0-overview"
                  {:state "approved"}
                  {:title "Bad overview" :sections ["Desired state" "Transition"]})
      (write-node root "p/02 Missing desired" "_0-overview"
                  {:state "approved"}
                  {:title "Missing desired" :sections ["Observed state"]})
      (write-node root "p/03 Legacy goal" "goal"
                  {:state "approved"}
                  {:title "Bad legacy goal" :sections ["Transition"]})
      ;; Non-reserved pure goal node without Transition remains valid.
      (write-node root "p/04 Extra" "milestone"
                  {:state "approved"}
                  {:title "Milestone" :sections ["Desired state"]})
      (let [[code out err] (run-cmd root "check" ["--json"])
            parsed (json/parse-string out true)
            codes-by-where (update-vals (group-by :where (:errors parsed)) #(set (map :code %)))]
        (is (= 1 code))
        (is (= "" err))
        (is (nil? (get codes-by-where "p/_0-overview.md")))
        (is (nil? (get codes-by-where "p/04 Extra/milestone.md")))
        (is (= #{"goal-has-transition"}
               (get codes-by-where "p/01 Has transition/_0-overview.md")))
        (is (= #{"goal-missing-desired"}
               (get codes-by-where "p/02 Missing desired/_0-overview.md")))
        (is (= #{"goal-has-transition" "goal-missing-desired"}
               (get codes-by-where "p/03 Legacy goal/goal.md")))))))

(deftest sentence-case-plan-directories-preserve-name-in-cross-plan-ids
  (with-temp-plan
    (fn [root]
      (write-node root "Standalone plans CLI" "_0-overview"
                  {:state "in-progress" :needs ["first-leaf"]}
                  {:title "Standalone plans CLI" :sections ["Desired state"]})
      (write-node root "Standalone plans CLI" "01 First leaf"
                  {:state "implemented"})
      (write-node root "Composable CLI wrappers" "_0-overview"
                  {:state "approved" :needs ["second-leaf"]}
                  {:title "Composable CLI wrappers" :sections ["Desired state"]})
      (write-node root "Composable CLI wrappers" "01 Second leaf"
                  {:state "approved" :needs ["Standalone plans CLI/first-leaf"]})
      (let [[code parsed _] (check-json root)]
        (is (= 0 code))
        (is (empty? (:errors parsed))))
      (let [[code parsed _] (check-json root "Composable CLI wrappers")]
        (is (= 0 code))
        (is (empty? (:errors parsed))))
      (let [[code out err] (run-cmd root "status" ["Standalone plans CLI"])]
        (is (= 0 code))
        (is (= "" err))
        (is (str/includes? out "Standalone plans CLI/ (🟡 1/2 done)")))
      (let [[code out err] (run-cmd root "ready")]
        (is (= 0 code))
        (is (= "" err))
        (is (str/includes? out "Composable CLI wrappers/second-leaf — Second leaf")))
      (let [[code out err] (run-cmd root "graph")]
        (is (= 0 code))
        (is (= "" err))
        (is (str/includes? out "subgraph sg_standalone_plans_cli[\"Standalone plans CLI\"]"))
        (is (str/includes? out "n_standalone_plans_cli_first_leaf --> n_composable_cli_wrappers_second_leaf")))
      (let [[code out err] (run-cmd root "graph" ["--format" "dot"])]
        (is (= 0 code))
        (is (= "" err))
        (is (str/includes? out "\"Standalone plans CLI/first-leaf\" -> \"Composable CLI wrappers/second-leaf\";"))))))

(defn- run-raw [& argv]
  (let [out (java.io.StringWriter.)
        err (java.io.StringWriter.)
        code (binding [*out* out
                       *err* err]
               (apply plans/-main argv))]
    [code (str out) (str err)]))

(deftest working-directory-flag-targets-external-repo-and-worktree
  (let [tmp (fs/create-temp-dir {:prefix "plans-c-flag-test-"})
        repo (fs/path tmp "repo")
        nested (fs/path repo "nested" "sub")
        plans-dir (fs/path repo "plans")
        custom-plans (fs/path repo "agents" "plans")
        other-plans (fs/path tmp "other-plans")
        not-a-dir (fs/path tmp "plain-file.txt")]
    (try
      (fs/create-dirs nested)
      (fs/create-dirs plans-dir)
      (fs/create-dirs custom-plans)
      (fs/create-dirs other-plans)
      (spit (str not-a-dir) "hello\n")

      (write-node plans-dir "demo" "01 Base" {:state "implemented"})
      (write-node plans-dir "demo" "02 Next" {:state "approved" :needs ["base"]})
      (write-node custom-plans "custom" "01 Custom step" {:state "approved"})
      (write-node other-plans "other" "01 Other step" {:state "approved"})

      ;; Basic -C <dir> for check, status, ready, graph
      (let [[code out _] (run-raw "-C" (str repo) "check" "--json")
            parsed (json/parse-string out true)]
        (is (= 0 code))
        (is (true? (:ok parsed)))
        (is (empty? (:errors parsed))))
      (let [[code out err] (run-raw "-C" (str repo) "status")]
        (is (= 0 code))
        (is (= "" err))
        (is (str/includes? out "demo/ (🟡 1/2 done)"))
        (is (str/includes? out "🟢 Next `next` [ready]")))
      (let [[code out err] (run-raw "-C" (str repo) "ready")]
        (is (= 0 code))
        (is (= "" err))
        (is (str/includes? out "demo/next — Next")))
      (let [[code out err] (run-raw "-C" (str repo) "graph" "demo")]
        (is (= 0 code))
        (is (= "" err))
        (is (str/includes? out "n_demo_base --> n_demo_next")))

      ;; Repeatable -C <dir> resolves left-to-right (relative to prior -C, reset on absolute)
      (is (= 0 (first (run-raw "-C" (str repo) "-C" "nested/sub" "-C" "../.." "check"))))
      (is (= 0 (first (run-raw "-C" (str nested) "-C" (str repo) "check"))))

      ;; Relative --plans resolves inside -C; absolute --plans overrides -C
      (let [[code out err] (run-raw "-C" (str repo) "ready" "--plans" "agents/plans")]
        (is (= 0 code))
        (is (= "" err))
        (is (str/includes? out "custom/custom-step — Custom step")))
      (let [[code out err] (run-raw "-C" (str repo) "ready" "--plans" (str other-plans))]
        (is (= 0 code))
        (is (= "" err))
        (is (str/includes? out "other/other-step — Other step")))

      ;; Invalid -C targets exit 2 (including nonexistent earlier step before a valid absolute path)
      (let [[code _ err] (run-raw "-C" (str (fs/path tmp "missing")) "check")]
        (is (= 2 code))
        (is (str/includes? err "cannot change to")))
      (let [[code _ err] (run-raw "-C" (str not-a-dir) "check")]
        (is (= 2 code))
        (is (str/includes? err "cannot change to")))
      (let [[code _ err] (run-raw "-C" (str (fs/path tmp "missing")) "-C" (str repo) "check")]
        (is (= 2 code))
        (is (str/includes? err "cannot change to")))

      ;; Packaged CLI subprocess check when PLANS_BIN is available
      (when-let [plans-bin (System/getenv "PLANS_BIN")]
        (let [res (p/shell {:dir (str tmp) :out :string :err :string :continue true}
                           plans-bin "-C" (str repo) "ready")]
          (is (= 0 (:exit res)))
          (is (= "" (:err res)))
          (is (str/includes? (:out res) "demo/next — Next"))))
      (finally
        (fs/delete-tree tmp)))))

(deftest working-directory-flag-staleness-checks-git-from-c-dir
  (let [tmp (fs/create-temp-dir {:prefix "plans-c-stale-test-"})
        custom-plans (fs/path tmp "agents" "plans")]
    (try
      (p/shell {:dir (str tmp) :out :string :err :string} "git" "init" "-q")
      (p/shell {:dir (str tmp) :out :string :err :string} "git" "config" "user.email" "test@example.com")
      (p/shell {:dir (str tmp) :out :string :err :string} "git" "config" "user.name" "Test")
      (spit (str (fs/path tmp "tracked.txt")) "v1\n")
      (p/shell {:dir (str tmp) :out :string :err :string} "git" "add" "tracked.txt")
      (p/shell {:dir (str tmp) :out :string :err :string} "git" "commit" "-q" "-m" "initial")
      (let [sha (str/trim (:out (p/shell {:dir (str tmp) :out :string} "git" "rev-parse" "--short" "HEAD")))]
        (spit (str (fs/path tmp "tracked.txt")) "v2\n")
        (p/shell {:dir (str tmp) :out :string :err :string} "git" "add" "tracked.txt")
        (p/shell {:dir (str tmp) :out :string :err :string} "git" "commit" "-q" "-m" "update tracked")
        (write-node custom-plans "p" "stale-node"
                    {:state "approved" :observed-commit sha :touches ["tracked.txt"]}
                    {:sections ["Observed state" "Desired state"]})
        (let [[code out err] (run-raw "-C" (str tmp) "check" "--plans" "agents/plans" "--stale")]
          (is (= 0 code))
          (is (= "" out))
          (is (str/includes? err "warning: p/stale-node.md:"))))
      (finally
        (fs/delete-tree tmp)))))

(deftest nested-plan-root-staleness-resolves-git-toplevel-without-c-flag
  (let [tmp (fs/create-temp-dir {:prefix "plans-nested-stale-test-"})
        nested-plans (fs/path tmp "agents" "plans")]
    (try
      (p/shell {:dir (str tmp) :out :string :err :string} "git" "init" "-q")
      (p/shell {:dir (str tmp) :out :string :err :string} "git" "config" "user.email" "test@example.com")
      (p/shell {:dir (str tmp) :out :string :err :string} "git" "config" "user.name" "Test")
      (spit (str (fs/path tmp "tracked.txt")) "v1\n")
      (spit (str (fs/path tmp "untouched.txt")) "v1\n")
      (p/shell {:dir (str tmp) :out :string :err :string} "git" "add" "tracked.txt" "untouched.txt")
      (p/shell {:dir (str tmp) :out :string :err :string} "git" "commit" "-q" "-m" "initial")
      (let [sha (str/trim (:out (p/shell {:dir (str tmp) :out :string} "git" "rev-parse" "--short" "HEAD")))]
        (spit (str (fs/path tmp "tracked.txt")) "v2\n")
        (p/shell {:dir (str tmp) :out :string :err :string} "git" "add" "tracked.txt")
        (p/shell {:dir (str tmp) :out :string :err :string} "git" "commit" "-q" "-m" "modify tracked")
        (write-node nested-plans "p" "stale-node"
                    {:state "approved" :observed-commit sha :touches ["tracked.txt"]}
                    {:sections ["Observed state" "Desired state"]})
        (write-node nested-plans "p" "fresh-node"
                    {:state "approved" :observed-commit sha :touches ["untouched.txt"]}
                    {:sections ["Observed state" "Desired state"]})
        ;; Direct compute-staleness without working-dir
        (let [[graph _] (plans/build (plans/read-plan nested-plans))
              stale-map (plans/compute-staleness nested-plans graph nil)]
          (is (contains? stale-map "p/stale-node"))
          (is (not (contains? stale-map "p/fresh-node"))))
        ;; CLI check --stale without -C
        (let [[code out err] (run-cmd nested-plans "check" ["--stale"])]
          (is (= 0 code))
          (is (= "" out))
          (is (str/includes? err "warning: p/stale-node.md:"))
          (is (not (str/includes? err "fresh-node.md"))))
        ;; CLI status --stale without -C
        (let [[code out _] (run-cmd nested-plans "status" ["--stale"])]
          (is (= 0 code))
          (is (str/includes? out "⚠️ stale (1)"))))
      (finally
        (fs/delete-tree tmp)))))

(deftest large-numeric-filename-prefixes-do-not-overflow
  (with-temp-plan
    (fn [root]
      (write-node root "p" "123456789012345678902 second-big" {:state "approved"})
      (write-node root "p" "123456789012345678901 first-big" {:state "approved"})
      (let [[code parsed _] (check-json root)]
        (is (= 0 code))
        (is (empty? (:errors parsed))))
      (let [[code out err] (run-cmd root "status")]
        (is (= 0 code))
        (is (= "" err))
        (is (< (str/index-of out "first-big") (str/index-of out "second-big"))))
      (let [[code out err] (run-cmd root "graph")]
        (is (= 0 code))
        (is (= "" err))
        (is (str/includes? out "n_p_first_big"))
        (is (str/includes? out "n_p_second_big"))))))

(deftest malformed-yaml-types-in-needs-and-touches-fail-schema
  (with-temp-plan
    (fn [root]
      (let [write-raw (fn [name fm]
                        (let [p (fs/path root "p" (str name ".md"))]
                          (fs/create-dirs (fs/parent p))
                          (spit (str p) (str "---\n" fm "\n---\n\n# Node\n\n## Desired state\n\nInvariant.\n"))))]
        (write-raw "map-touches" "state: proposed\ntouches: {foo: bar}")
        (write-raw "bool-needs" "state: proposed\nneeds: true")
        (write-raw "num-needs" "state: proposed\nneeds: 42")
        (write-raw "list-map-touches" "state: proposed\ntouches:\n  - {foo: bar}")
        (write-raw "list-bool-needs" "state: proposed\nneeds:\n  - true")
        (let [[code out err] (run-cmd root "check" ["--json"])
              parsed (json/parse-string out true)
              codes-by-where (update-vals (group-by :where (:errors parsed)) #(set (map :code %)))]
          (is (= 1 code))
          (is (= "" err))
          (is (contains? (get codes-by-where "p/map-touches.md") "schema"))
          (is (contains? (get codes-by-where "p/bool-needs.md") "schema"))
          (is (contains? (get codes-by-where "p/num-needs.md") "schema"))
          (is (contains? (get codes-by-where "p/list-map-touches.md") "schema"))
          (is (contains? (get codes-by-where "p/list-bool-needs.md") "schema")))))))

(deftest duplicate-node-ids-preserve-earlier-node-diagnostics
  (with-temp-plan
    (fn [root]
      (write-node root "p" "01-first"
                  {:id "shared" :state "approved" :needs ["nowhere"]}
                  {:body "## Desired state\n\nMissing H1 title.\n"})
      (write-node root "p" "02-second"
                  {:id "shared" :state "approved"}
                  {:title "Valid second"})
      (let [[code out err] (run-cmd root "check" ["--json"])
            parsed (json/parse-string out true)
            codes-by-where (update-vals (group-by :where (:errors parsed)) #(set (map :code %)))]
        (is (= 1 code))
        (is (= "" err))
        (is (contains? (get codes-by-where "p/02-second.md") "duplicate-id"))
        (is (contains? (get codes-by-where "p/01-first.md") "missing-title"))
        (is (contains? (get codes-by-where "p/01-first.md") "missing-link"))))))

(deftest stale-skips-closed-nodes-and-handles-repo-qualified-touches
  ;; Unit tests for repo-qualified touches parsing and overlap collision keys
  (is (= {:repo "org/repo" :path "src/api.rs"}
         (plans/parse-repo-qualified-touch "org/repo:src/api.rs")))
  (is (= {:repo "org/repo" :path "src/api"}
         (plans/parse-repo-qualified-touch "org/repo:src/api/")))
  (is (nil? (plans/parse-repo-qualified-touch "src/api.rs")))
  (is (nil? (plans/parse-repo-qualified-touch "./foo:bar")))
  (is (true? (plans/bare-repo-ref? "org/repo")))
  (is (true? (plans/bare-repo-ref? "src/foo.rs")))
  (is (false? (plans/bare-repo-ref? "src/auth/")))
  (is (false? (plans/bare-repo-ref? "src/a/b.rs")))
  (is (false? (plans/bare-repo-ref? "src/*")))
  (is (false? (plans/bare-repo-ref? "org/..")))
  (is (true? (plans/touches-overlap? "org/repo" "org/repo")))
  (is (true? (plans/touches-overlap? "org/repo" "org/repo:src/api.rs")))
  (is (true? (plans/touches-overlap? "org/repo:src/api.rs" "org/repo")))
  (is (true? (plans/touches-overlap? "org/repo:src/api/" "org/repo:src/api/routes.rs")))
  (is (true? (plans/touches-overlap? "org/repo:*" "org/repo:README.md")))
  (is (false? (plans/touches-overlap? "org/repo:src/api.rs" "org/repo:src/ui.rs")))
  (is (false? (plans/touches-overlap? "org/repo:src/api.rs" "other/repo:src/api.rs")))
  (is (false? (plans/touches-overlap? "org/repo:src/api.rs" "src/api.rs")))

  ;; Parallel wave scheduling treats repo-qualified touches as collision keys
  (with-temp-plan
    (fn [root]
      (write-overview root "p" {:state "approved" :needs ["r1" "r2" "r3" "r4"]})
      (write-node root "p" "r1" {:state "approved" :touches ["org/repo"]})
      (write-node root "p" "r2" {:state "approved" :touches ["org/repo:src/api.rs"]})
      (write-node root "p" "r3" {:state "approved" :touches ["other/repo:src/api.rs"]})
      (write-node root "p" "r4" {:state "approved" :touches ["org/repo:src/ui.rs"]})
      (let [[code out err] (run-cmd root "ready" ["p" "--json"])
            parsed (json/parse-string out true)]
        (is (= 0 code))
        (is (= "" err))
        ;; r1 collides with r2 and r4 (whole repo vs repo:path), while r3 (other/repo) runs in Wave 1.
        ;; Wave 2 schedules r2 and r4 in parallel because their paths inside org/repo are disjoint.
        (is (= [["r1" "r3"] ["r2" "r4"]]
               (mapv #(mapv :slug %) (:waves parsed)))))))

  ;; End-to-end git --stale checks: closed nodes skipped, foreign repo touches skipped, local 2-segment paths checked
  (let [tmp (fs/create-temp-dir {:prefix "plans-stale-cross-repo-"})
        plans-dir (fs/path tmp "plans")]
    (try
      (p/shell {:dir (str tmp) :out :string :err :string} "git" "init" "-q")
      (p/shell {:dir (str tmp) :out :string :err :string} "git" "config" "user.email" "test@example.com")
      (p/shell {:dir (str tmp) :out :string :err :string} "git" "config" "user.name" "Test")
      (fs/create-dirs (fs/path tmp "src"))
      (fs/create-dirs (fs/path tmp "a"))
      (spit (str (fs/path tmp "tracked.txt")) "v1\n")
      (spit (str (fs/path tmp "src" "foo.rs")) "v1\n")
      (spit (str (fs/path tmp "src" "deleted.rs")) "v1\n")
      (spit (str (fs/path tmp "a" "b")) "v1\n")
      (p/shell {:dir (str tmp) :out :string :err :string} "git" "add" "tracked.txt" "src/foo.rs" "src/deleted.rs" "a/b")
      (p/shell {:dir (str tmp) :out :string :err :string} "git" "commit" "-q" "-m" "initial")
      (let [sha (str/trim (:out (p/shell {:dir (str tmp) :out :string} "git" "rev-parse" "--short" "HEAD")))]
        (spit (str (fs/path tmp "tracked.txt")) "v2\n")
        (spit (str (fs/path tmp "src" "foo.rs")) "v2\n")
        (spit (str (fs/path tmp "a" "b")) "v2\n")
        (fs/delete (fs/path tmp "src" "deleted.rs"))
        (p/shell {:dir (str tmp) :out :string :err :string} "git" "add" "-A")
        (p/shell {:dir (str tmp) :out :string :err :string} "git" "commit" "-q" "-m" "modify local paths")
        (write-overview plans-dir "p"
                        {:state "approved"
                         :needs ["done-node" "foreign-path" "foreign-bare" "local-src" "local-ab" "local-deleted" "mixed-local"]})
        (write-node plans-dir "p" "done-node"
                    {:state "implemented" :observed-commit sha :touches ["tracked.txt"]})
        (write-node plans-dir "p" "dropped-node"
                    {:state "dropped" :observed-commit sha :touches ["tracked.txt"]})
        ;; Foreign observed-commit SHA from another repo must NOT cause git error when all touches are foreign
        (write-node plans-dir "p" "foreign-path"
                    {:state "approved" :observed-commit "deadbeef" :touches ["org/other-repo:src/api.rs"]})
        (write-node plans-dir "p" "foreign-bare"
                    {:state "approved" :observed-commit "deadbeef" :touches ["org/other-repo"]})
        ;; Local two-segment paths still detect staleness (including deleted tracked file)
        (write-node plans-dir "p" "local-src"
                    {:state "approved" :observed-commit sha :touches ["src/foo.rs"]})
        (write-node plans-dir "p" "local-ab"
                    {:state "approved" :observed-commit sha :touches ["a/b"]})
        (write-node plans-dir "p" "local-deleted"
                    {:state "approved" :observed-commit sha :touches ["src/deleted.rs"]})
        ;; Mixed foreign + local touches checks only the local path cleanly
        (write-node plans-dir "p" "mixed-local"
                    {:state "approved" :observed-commit sha :touches ["org/other-repo:src/api.rs" "tracked.txt"]})
        (let [[code parsed err] (check-json plans-dir "--stale")
              stale-nodes (set (map :node (filter #(= "stale" (:code %)) (:warnings parsed))))
              failed-nodes (set (map :node (filter #(= "stale-check-failed" (:code %)) (:warnings parsed))))]
          (is (= 0 code))
          (is (= "" err))
          (is (empty? failed-nodes))
          (is (= #{"p/local-src" "p/local-ab" "p/local-deleted" "p/mixed-local"}
                 stale-nodes))))
      (finally
        (fs/delete-tree tmp)))))

(deftest status-open-count-invariant-closeable-goals-and-human-gates
  (with-temp-plan
    (fn [root]
      (write-overview root "p"
                      {:state "approved" :needs ["ready-leaf" "blocked-leaf" "active-leaf" "closeable-goal" "closeable-no-needs" "blocked-goal" "gate-leaf" "gate-goal"]})
      (write-node root "p" "done-leaf" {:state "implemented"})
      (write-node root "p" "dropped-leaf" {:state "dropped"})
      (write-node root "p" "ready-leaf" {:state "approved" :needs ["done-leaf"]})
      (write-node root "p" "gate-leaf" {:state "proposed"})
      (write-node root "p" "blocked-leaf" {:state "approved" :needs ["gate-leaf"]})
      (write-node root "p" "gate-goal" {:state "proposed"} {:sections ["Desired state"]})
      (write-node root "p" "active-leaf" {:state "in-progress" :needs ["gate-goal"]})
      ;; Proposed node blocking only another proposed node is NOT a gate
      (write-node root "p" "proposed-base" {:state "proposed"})
      (write-node root "p" "proposed-free" {:state "proposed" :needs ["proposed-base"]})
      ;; Closeable goals: approved pure goals whose needs are all implemented (or empty)
      (write-node root "p" "closeable-goal" {:state "approved" :needs ["done-leaf"]}
                  {:sections ["Desired state"]})
      (write-node root "p" "closeable-no-needs" {:state "approved"}
                  {:sections ["Desired state"]})
      ;; Blocked pure goal
      (write-node root "p" "blocked-goal" {:state "approved" :needs ["ready-leaf"]}
                  {:sections ["Desired state"]})

      (let [[code out err] (run-cmd root "status" ["p" "--json"])
            parsed (json/parse-string out true)
            {:keys [total open ready blocked in_progress proposed closeable implemented dropped]} (:totals parsed)
            by-slug (into {} (map (juxt :slug identity)) (:nodes parsed))]
        (is (= 0 code))
        (is (= "" err))
        ;; Arithmetic invariants
        (is (= open (+ ready blocked in_progress proposed closeable)))
        (is (= total (+ open implemented dropped)))
        (is (= 1 ready))
        (is (= 3 blocked)) ;; blocked-leaf, blocked-goal, and p/_0-overview (goal)
        (is (= 1 in_progress))
        (is (= 4 proposed)) ;; gate-leaf, gate-goal, proposed-base, proposed-free
        (is (= 2 closeable)) ;; closeable-goal, closeable-no-needs
        (is (= 1 implemented))
        (is (= 1 dropped))
        ;; Closeable and gate flags in JSON
        (is (true? (:closeable (get by-slug "closeable-goal"))))
        (is (true? (:closeable (get by-slug "closeable-no-needs"))))
        (is (false? (:closeable (get by-slug "blocked-goal"))))
        (is (true? (:gate (get by-slug "gate-leaf"))))
        (is (true? (:gate (get by-slug "gate-goal"))))
        (is (not (:gate (get by-slug "proposed-base"))))
        (is (not (:gate (get by-slug "proposed-free")))))

      (let [[code out err] (run-cmd root "status" ["p"])]
        (is (= 0 code))
        (is (= "" err))
        (is (str/starts-with? out "Total: 13 | open: 11 (ready: 1, blocked: 3, in-progress: 1, proposed: 4, closeable: 2) | implemented: 1 | dropped: 1"))
        (is (str/includes? out "🚧 Gate leaf `gate-leaf` [proposed, gate]"))
        (is (str/includes? out "🚧 🎯 Gate goal `gate-goal` [goal, proposed, gate]"))
        (is (str/includes? out "📝 Proposed base `proposed-base` [proposed]"))
        (is (str/includes? out "🟢 🎯 Closeable goal `closeable-goal` [goal, closeable]")))

      (let [[code out err] (run-cmd root "ready" ["p"])]
        (is (= 0 code))
        (is (= "" err))
        (is (str/includes? out "Ready to close (goals):"))
        (is (str/includes? out "  closeable-goal — Closeable goal"))
        (is (str/includes? out "  closeable-no-needs — Closeable no needs")))))

  ;; When ONLY closeable goals exist (zero ready transitions), `plans ready` surfaces them instead of "No ready transitions."
  (with-temp-plan
    (fn [root]
      (write-overview root "done-work" {:state "approved" :needs ["step"]} {:title "Done work"})
      (write-node root "done-work" "step" {:state "implemented"})
      (let [[code out err] (run-cmd root "ready" ["done-work"])]
        (is (= 0 code))
        (is (= "" err))
        (is (not (str/includes? out "No ready transitions.")))
        (is (str/includes? out "Ready to close (goals):\n  goal — Done work"))))))

(deftest structural-warning-lints-and-strict-flag
  ;; Compliant fractal plan (with L1 bold Non-Goals lead-in, L2 overview without Non-Goals, and dropped child)
  ;; passes `check --strict` cleanly with zero warnings
  (with-temp-plan
    (fn [root]
      (write-node root "clean" "_0-overview"
                  {:state "approved" :needs ["core-goal"]}
                  {:body "# Clean plan\n\nConcise summary paragraph.\n\n- **Non-goals:** Out of scope.\n\n## Desired state\n\nAll domains green.\n\n### Check\n\nRun checks.\n"})
      (write-node root "clean/01 Core" "_0-overview"
                  {:state "in-progress" :needs ["leaf-a"]}
                  {:body "# Core domain\n\n## Desired state\n\nCore works.\n\n### Check\n\nRun core tests.\n"})
      (write-node root "clean/01 Core" "01 Leaf a" {:state "approved"})
      (write-node root "clean/01 Core" "02 Abandoned" {:state "dropped"})
      (write-node root "clean" "_1-decisions" {:state "proposed"} {:body "# Decisions\n"})
      ;; Replace _1-decisions with non-node content (no state frontmatter)
      (spit (str (fs/path root "clean" "_1-decisions.md")) "# Decisions\n\nRationale.\n")
      (fs/create-dirs (fs/path root "clean" "_data"))
      (spit (str (fs/path root "clean" "_data" "raw.md")) "Raw evidence.\n")
      (is (= [0 "" ""] (run-cmd root "check")))
      (is (= [0 "" ""] (run-cmd root "check" ["--strict"])))
      (let [[code parsed err] (check-json root "--strict")]
        (is (= 0 code))
        (is (= "" err))
        (is (true? (:ok parsed)))
        (is (empty? (:errors parsed)))
        (is (empty? (:warnings parsed))))))

  ;; Verify all 7 warning lints and --strict exit behavior
  (with-temp-plan
    (fn [root]
      ;; 1. missing-overview: plan `no-ov` has no _0-overview.md
      (write-node root "no-ov" "01 Step" {:state "approved"})

      ;; 2. missing-lead-summary, missing-check (fenced Check must not count), missing-non-goals, unwired-children
      (write-node root "lints" "_0-overview"
                  {:state "approved" :needs ["wired-leaf"]}
                  {:body "# Lints plan\n\n## Desired state\n\n```markdown\n### Check\n```\n"})
      (write-node root "lints" "01 Wired leaf" {:state "approved"})
      (write-node root "lints" "02 Unwired leaf" {:state "approved"})
      (write-node root "lints" "03 Dropped leaf" {:state "dropped"})
      ;; Proposed overview does NOT trigger unwired-children
      (write-node root "lints/draft-domain" "_0-overview"
                  {:state "proposed"}
                  {:body "# Draft domain\n\n## Desired state\n\nDraft.\n"})
      (write-node root "lints/draft-domain" "01 Draft leaf" {:state "proposed"})

      ;; 3. closeable-goal: approved pure-goal with all needs implemented
      (write-node root "lints" "04 Done leaf" {:state "implemented"})
      (write-node root "lints" "05 Ready milestone"
                  {:state "approved" :needs ["done-leaf"]}
                  {:sections ["Desired state"]})

      ;; 4. legacy-alias: goal.md, _2-decisions.md, data/
      (write-node root "legacy" "goal"
                  {:state "proposed"}
                  {:body "# Legacy plan\n\nSummary.\n\n## Non-Goals\n\nNone.\n\n## Desired state\n\nDone.\n\n### Check\n\nTest.\n"})
      (spit (str (fs/path root "legacy" "_2-decisions.md")) "# Old decisions\n")
      (fs/create-dirs (fs/path root "legacy" "data"))
      (spit (str (fs/path root "legacy" "data" "dump.md")) "Raw.\n")

      ;; Without --strict: exit 0, :ok true, all warnings have severity "warning"
      (let [[code parsed err] (check-json root)
            warnings (:warnings parsed)
            codes (set (map :code warnings))
            by-code (group-by :code warnings)]
        (is (= 0 code))
        (is (= "" err))
        (is (true? (:ok parsed)))
        (is (empty? (:errors parsed)))
        (is (every? #(= "warning" (:severity %)) warnings))
        (is (= #{"missing-overview"
                 "missing-lead-summary"
                 "missing-check"
                 "missing-non-goals"
                 "unwired-children"
                 "closeable-goal"
                 "legacy-alias"}
               codes))
        (is (= #{"no-ov/"} (set (map :where (get by-code "missing-overview")))))
        (is (= #{"lints/_0-overview.md"} (set (map :where (get by-code "missing-lead-summary")))))
        (is (= #{"lints/_0-overview.md" "lints/draft-domain/_0-overview.md"}
               (set (map :where (get by-code "missing-check")))))
        (is (= #{"lints/_0-overview.md"} (set (map :where (get by-code "missing-non-goals")))))
        ;; unwired-children flags lints/_0-overview.md (not Draft domain which is proposed, and excludes dropped-leaf)
        (let [unwired-list (get by-code "unwired-children")]
          (is (= 1 (count unwired-list)))
          (is (= "lints/_0-overview.md" (:where (first unwired-list))))
          (is (not (some #(= "lints/dropped-leaf" %) (:unwired (first unwired-list)))))
          (is (some #(= "lints/unwired-leaf" %) (:unwired (first unwired-list)))))
        (is (= #{"lints/05 Ready milestone.md"} (set (map :where (get by-code "closeable-goal")))))
        (is (= #{"legacy/goal.md" "legacy/_2-decisions.md" "legacy/data/"}
               (set (map :where (get by-code "legacy-alias"))))))

      ;; Human output without --strict: prints warnings on stderr, exits 0
      (let [[code out err] (run-cmd root "check")]
        (is (= 0 code))
        (is (= "" out))
        (is (str/includes? err "warning: no-ov/:"))
        (is (str/includes? err "warning: legacy/goal.md:")))

      ;; With --strict: exit 1 and :ok false
      (let [[code parsed err] (check-json root "--strict")]
        (is (= 1 code))
        (is (= "" err))
        (is (false? (:ok parsed)))
        (is (seq (:warnings parsed))))
      (let [[code out err] (run-cmd root "check" ["--strict"])]
        (is (= 1 code))
        (is (= "" out))
        (is (str/includes? err "warning:"))))))

(deftest graph-levels-direction-and-open-filtering
  (with-temp-plan
    (fn [root]
      ;; Plan A: multi-domain plan with L1 overview, one closed domain, one open domain with overview,
      ;; and one open domain WITHOUT L2 overview (must NOT create a false cycle with plan goal)
      (write-overview root "plan-a"
                      {:state "approved" :needs ["done-domain-goal" "core-step" "ui-goal"]}
                      {:title "Plan A"})
      (write-overview root "plan-a/01 Done domain"
                      {:state "implemented" :needs ["old-step"]}
                      {:title "Done domain"})
      (write-node root "plan-a/01 Done domain" "01 Old step" {:state "implemented"})
      (write-node root "plan-a/02 Core" "01 Core step" {:state "approved" :needs ["old-step"]})
      (write-overview root "plan-a/03 UI"
                      {:state "approved" :needs ["ui-step"]}
                      {:title "UI domain"})
      (write-node root "plan-a/03 UI" "01 UI step" {:state "approved" :needs ["core-step"]})

      ;; Plan B: flat plan (no subdirs) depending on Plan A's UI leaf
      (write-overview root "plan-b"
                      {:state "approved" :needs ["consume"]}
                      {:title "Plan B"})
      (write-node root "plan-b" "01 Consume" {:state "approved" :needs ["plan-a/ui-step"]})

      ;; Plan C: completely implemented plan
      (write-overview root "plan-c"
                      {:state "implemented" :needs ["finished"]}
                      {:title "Plan C"})
      (write-node root "plan-c" "01 Finished" {:state "implemented"})

      ;; Leaf level with --direction LR and --open omits closed nodes and closed subgraphs
      (let [[code out err] (run-cmd root "graph" ["plan-a" "--direction" "LR" "--open"])]
        (is (= 0 code))
        (is (= "" err))
        (is (str/starts-with? out "flowchart LR\n"))
        (is (not (str/includes? out "Done domain")))
        (is (not (str/includes? out "old_step")))
        (is (str/includes? out "n_plan_a_core_step --> n_plan_a_ui_step")))

      ;; Domain level single plan with --direction LR collapses leaves and lifts cross-domain edges
      (let [[code out err] (run-cmd root "graph" ["plan-a" "--level" "domain" "--direction" "LR"])]
        (is (= 0 code))
        (is (= "" err))
        (is (str/starts-with? out "flowchart LR\n"))
        ;; Leaf nodes must not appear
        (is (not (str/includes? out "n_plan_a_ui_step")))
        (is (not (str/includes? out "n_plan_a_old_step")))
        ;; Domain reps appear (overview for 01 & 03, synthetic dir for 02, plus L1 goal)
        (is (str/includes? out "n_plan_a_done_domain_goal[\"Done domain\"]"))
        (is (str/includes? out "n_plan_a_02_core[\"02 Core\"]"))
        (is (str/includes? out "n_plan_a_ui_goal[\"UI domain\"]"))
        (is (str/includes? out "n_plan_a_goal[\"Plan A\"]"))
        ;; Lifted cross-domain edges (old-step -> core-step, core-step -> ui-step, domains -> goal)
        (is (str/includes? out "n_plan_a_done_domain_goal --> n_plan_a_02_core"))
        (is (str/includes? out "n_plan_a_02_core --> n_plan_a_ui_goal"))
        (is (str/includes? out "n_plan_a_02_core --> n_plan_a_goal"))
        (is (str/includes? out "n_plan_a_ui_goal --> n_plan_a_goal"))
        ;; No reverse false cycle from goal back to ui-goal or 02 Core
        (is (not (str/includes? out "n_plan_a_goal -->"))))

      ;; Multi-plan domain level with --open lifts cross-plan leaf edge and omits closed Plan C & Done domain
      (let [[code out err] (run-cmd root "graph" ["--level" "domain" "--direction" "LR" "--open"])]
        (is (= 0 code))
        (is (= "" err))
        (is (str/starts-with? out "flowchart LR\n"))
        (is (not (str/includes? out "plan-c")))
        (is (not (str/includes? out "Done domain")))
        ;; Plan B flat leaf `consume` collapsed into `plan-b/goal`; edge from `plan-a/ui-step` lifted to `plan-a/ui-goal --> plan-b/goal`
        (is (str/includes? out "n_plan_a_ui_goal --> n_plan_b_goal")))

      ;; Plan level with DOT format, --direction LR, and --open
      (let [[code out err] (run-cmd root "graph" ["--level" "plan" "--format" "dot" "--direction" "LR" "--open"])]
        (is (= 0 code))
        (is (= "" err))
        (is (str/includes? out "rankdir=LR;"))
        (is (str/includes? out "\"plan-a/goal\" [label=\"Plan A\"];"))
        (is (str/includes? out "\"plan-b/goal\" [label=\"Plan B\"];"))
        (is (not (str/includes? out "plan-c")))
        (is (str/includes? out "\"plan-a/goal\" -> \"plan-b/goal\";"))))))

(deftest missing-plan-root-hints-agents-plans
  (let [tmp (fs/canonicalize (fs/create-temp-dir {:prefix "plans-hint-test-"}))
        repo-with-agents (fs/path tmp "has-agents")
        repo-empty (fs/path tmp "empty")]
    (try
      (fs/create-dirs (fs/path repo-with-agents "agents" "plans" "alpha"))
      (fs/create-dirs repo-empty)
      ;; Default `plans/` missing, no preferences, `agents/plans/` exists -> includes concise hint
      (let [[code out err] (run-raw "-C" (str repo-with-agents) "check")]
        (is (= 2 code))
        (is (= "" out))
        (is (str/includes? err "no plan folder at"))
        (is (str/includes? err "--plans agents/plans"))
        (is (str/includes? err "- Plan root: agents/plans")))
      ;; Explicit missing --plans does NOT emit agents/plans hint
      (let [[code _ err] (run-raw "-C" (str repo-with-agents) "check" "--plans" "custom/plans")]
        (is (= 2 code))
        (is (not (str/includes? err "--plans agents/plans"))))
      ;; Configured Plan root in preferences pointing to missing dir does NOT emit agents/plans hint
      (let [prefs (fs/path repo-with-agents ".agents" "skills" "software-design-declarative-plan-graph.preferences.md")]
        (fs/create-dirs (fs/parent prefs))
        (spit (str prefs) "- Plan root: `docs/plans`\n")
        (let [[code _ err] (run-raw "-C" (str repo-with-agents) "check")]
          (is (= 2 code))
          (is (not (str/includes? err "--plans agents/plans")))))
      ;; When neither plans/ nor agents/plans/ exists -> no hint
      (let [[code _ err] (run-raw "-C" (str repo-empty) "check")]
        (is (= 2 code))
        (is (str/includes? err "no plan folder at"))
        (is (not (str/includes? err "--plans agents/plans"))))
      (finally
        (fs/delete-tree tmp)))))

(def ^:private golden-fixtures-root
  (fs/canonicalize (fs/path (fs/parent *file*) ".." "fixtures" "plans")))

(defn- golden-tree [name]
  (fs/path golden-fixtures-root name))

(defn- golden-expected [filename]
  (slurp (str (fs/path golden-fixtures-root "expected" filename))))

(deftest golden-valid-fixture-check-ready-status-and-graph
  (let [root (golden-tree "valid")]
    ;; check and check --strict pass cleanly with zero warnings
    (is (= [0 "" ""] (run-cmd root "check")))
    (is (= [0 "" ""] (run-cmd root "check" ["--strict"])))
    (let [[code parsed err] (check-json root "--strict")]
      (is (= 0 code))
      (is (= "" err))
      (is (true? (:ok parsed)))
      (is (empty? (:errors parsed)))
      (is (empty? (:warnings parsed))))

    ;; ready matches golden human output and structured JSON waves/conflicts
    (is (= [0 (golden-expected "valid-ready.txt") ""]
           (run-cmd root "ready")))
    (let [[code out err] (run-cmd root "ready" ["--json"])
          parsed (json/parse-string out true)]
      (is (= 0 code))
      (is (= "" err))
      (is (= [["add-cli-format" "add-doc-index"] ["add-cli-help"]]
             (mapv #(mapv :slug %) (:waves parsed))))
      (is (= ["extend-parser"]
             (mapv :slug (:conflicts parsed))))
      (is (empty? (:closeable-goals parsed))))

    ;; status matches golden output and --open omits closed/dropped nodes
    (is (= [0 (golden-expected "valid-status.txt") ""]
           (run-cmd root "status")))
    (let [[code out err] (run-cmd root "status" ["--open"])]
      (is (= 0 code))
      (is (= "" err))
      (is (not (str/includes? out "`bootstrap-schema`")))
      (is (not (str/includes? out "`legacy-adapter`")))
      (is (str/includes? out "`add-cli-format`"))
      (is (str/includes? out "`adopt-format`")))

    ;; graph matches golden leaf Mermaid, domain LR Mermaid, and plan open DOT
    (is (= [0 (golden-expected "valid-graph-leaf.mmd") ""]
           (run-cmd root "graph")))
    (is (= [0 (golden-expected "valid-graph-domain-lr.mmd") ""]
           (run-cmd root "graph" ["--level" "domain" "--direction" "LR"])))
    (is (= [0 (golden-expected "valid-graph-plan-open.dot") ""]
           (run-cmd root "graph" ["--level" "plan" "--format" "dot" "--direction" "LR" "--open"])))))

(deftest golden-invalid-fixture-check-and-fail-closed-commands
  (let [root (golden-tree "invalid")
        [code parsed err] (check-json root)
        errors (:errors parsed)
        by-code (group-by :code errors)]
    (is (= 1 code))
    (is (= "" err))
    (is (false? (:ok parsed)))
    (is (empty? (:warnings parsed)))
    (is (= #{"schema" "missing-link" "lifecycle" "missing-section" "cycle"}
           (set (keys by-code))))
    (is (= 3 (count (get by-code "schema"))))
    (is (= #{"broken/01 Bad schema.md"}
           (set (map :where (get by-code "schema")))))
    (is (= #{"broken/02 Missing dep.md"}
           (set (map :where (get by-code "missing-link")))))
    (is (= #{"broken/05 Done needs open.md"}
           (set (map :where (get by-code "lifecycle")))))
    (is (= #{"broken/06 Missing section.md"}
           (set (map :where (get by-code "missing-section")))))
    (is (= [["broken/cycle-alpha" "broken/cycle-beta"]]
           (mapv :nodes (get by-code "cycle"))))

    ;; Commands that depend on a valid graph fail closed with empty stdout
    (doseq [cmd ["ready" "status" "graph"]]
      (let [[cmd-code out cmd-err] (run-cmd root cmd)]
        (is (= 1 cmd-code) (str cmd " should fail on invalid fixture"))
        (is (= "" out) (str cmd " should emit empty stdout on invalid fixture"))
        (is (not (str/blank? cmd-err)) (str cmd " should report diagnostics on stderr"))))))

(deftest golden-warnings-fixture-strict-vs-non-strict
  (let [root (golden-tree "warnings")
        [code parsed err] (check-json root)
        warnings (:warnings parsed)]
    (is (= 0 code))
    (is (= "" err))
    (is (true? (:ok parsed)))
    (is (empty? (:errors parsed)))
    (is (= #{"missing-lead-summary"
             "missing-check"
             "missing-non-goals"
             "unwired-children"
             "closeable-goal"}
           (set (map :code warnings))))
    (let [[strict-code strict-parsed strict-err] (check-json root "--strict")]
      (is (= 1 strict-code))
      (is (= "" strict-err))
      (is (false? (:ok strict-parsed)))
      (is (= (count warnings) (count (:warnings strict-parsed)))))))

(deftest parse-body-respects-nested-four-backtick-and-tilde-fences
  ;; 4-backtick outer fence enclosing a 3-backtick inner fence must not close early and leak `## Transition` or `### Check`
  (let [body (str "# Overview with nested fences\n\n"
                  "Summary line.\n\n"
                  "## Non-Goals\n\nNone.\n\n"
                  "## Desired state\n\n"
                  "````markdown\n"
                  "# Example leaf\n\n"
                  "```mermaid\n"
                  "flowchart LR\n"
                  "  A --> B\n"
                  "```\n\n"
                  "## Transition\n\n"
                  "1. Example step inside 4-backtick fence.\n\n"
                  "### Check\n\n"
                  "- Example check inside 4-backtick fence.\n"
                  "````\n\n"
                  "~~~~markdown\n"
                  "~~~diff\n"
                  "-old\n"
                  "+new\n"
                  "~~~\n\n"
                  "## Observed state\n\n"
                  "Inside tilde fence.\n"
                  "~~~~\n")
        parsed (plans/parse-body body)]
    (is (= "Overview with nested fences" (:title parsed)))
    (is (= #{"non-goals" "desired state"} (:sections parsed)))
    (is (false? (:has-check? parsed)))
    (is (true? (:has-non-goals? parsed)))
    (is (true? (:lead-summary? parsed))))

  ;; CommonMark §4.5: backtick info strings containing backticks do not open a fence
  (let [body (str "# Inline code line\n\n"
                  "```inline```\n\n"
                  "## Desired state\n\nReal section.\n")
        parsed (plans/parse-body body)]
    (is (= #{"desired state"} (:sections parsed))))

  ;; End-to-end overview node with 4-backtick nested example passes `plans check --strict` without `goal-has-transition`
  (with-temp-plan
    (fn [root]
      (write-node root "p" "_0-overview"
                  {:state "approved" :needs ["step"]}
                  {:body (str "# Plan with example\n\n"
                              "Summary paragraph.\n\n"
                              "## Non-Goals\n\nOut of scope.\n\n"
                              "## Desired state\n\n"
                              "````markdown\n"
                              "```diff\n-a\n+b\n```\n\n"
                              "## Transition\n\nNot a real transition.\n"
                              "````\n\n"
                              "### Check\n\nReal check.\n")})
      (write-node root "p" "01 Step" {:state "approved"})
      (is (= [0 "" ""] (run-cmd root "check" ["--strict"]))))))

(deftest markdown-link-pure-helpers
  ;; RFC 3986 percent-decoding preserves literal `+` and decodes UTF-8 sequences
  (is (= {:ok "01 Domain/01 Leaf.md"} (plans/decode-percent-uri "01%20Domain/01%20Leaf.md")))
  (is (= {:ok "c++_abi.md"} (plans/decode-percent-uri "c++_abi.md")))
  (is (= {:ok "a+b c.md"} (plans/decode-percent-uri "a+b%20c.md")))
  (is (= {:ok "café.md"} (plans/decode-percent-uri "caf%C3%A9.md")))
  (is (:error (plans/decode-percent-uri "bad%2")))
  (is (:error (plans/decode-percent-uri "bad%ZZ.md")))

  ;; Exact `github-slugger` punctuation and whitespace parity
  (is (= "boundaries--cross-plan-order" (plans/gfm-heading-slug "Boundaries & cross-plan order")))
  (is (= "before--after" (plans/gfm-heading-slug "Before → After")))
  (is (= "stage-12-parsing-withfigautocomplete"
         (plans/gfm-heading-slug "Stage 1–2 parsing: @withfig/autocomplete")))
  (is (= "optional-cli-plans" (plans/gfm-heading-slug "Optional CLI (plans)")))
  (is (= "snake_case-and-kebab-case" (plans/gfm-heading-slug "snake_case and kebab-case")))

  ;; External URI filtering and query/fragment splitting
  (is (nil? (plans/split-link-destination "https://example.com/a#b")))
  (is (nil? (plans/split-link-destination "http://example.com")))
  (is (nil? (plans/split-link-destination "mailto:dev@example.com")))
  (is (nil? (plans/split-link-destination "tel:+15551234")))
  (is (nil? (plans/split-link-destination "data:text/plain,hello")))
  (is (nil? (plans/split-link-destination "//cdn.example.com/a.png")))
  (is (= {:destination "../../src/core.rs?plain=1#L10-L25"
          :raw-path "../../src/core.rs"
          :raw-fragment "L10-L25"}
         (plans/split-link-destination "../../src/core.rs?plain=1#L10-L25")))
  (is (= {:destination "#desired-state"
          :raw-path ""
          :raw-fragment "desired-state"}
         (plans/split-link-destination "#desired-state")))

  ;; `blank-frontmatter` preserves exact 1-based line numbers
  (let [raw "---\nstate: approved\n---\n\n# Title\n"
        blanked (plans/blank-frontmatter raw)]
    (is (= "\n\n\n\n# Title\n" blanked))
    (is (= (count (str/split raw #"\n" -1))
           (count (str/split blanked #"\n" -1))))))

(deftest markdown-link-and-gfm-anchor-validation
  ;; 1. Clean plan exercising spaces, %20, literal `+`, GFM punctuation slugs, duplicate headings,
  ;; HTML anchors, code/comment immunity, external URLs, directories, repo-relative files, and _data/ exclusion
  (let [tmp (fs/create-temp-dir {:prefix "plans-links-valid-"})
        root (fs/path tmp "plans")]
    (try
      (fs/create-dirs (fs/path tmp "docs" "adr"))
      (fs/create-dirs (fs/path tmp "src"))
      (fs/create-dirs (fs/path root "01 Plan" "_data"))
      (fs/create-dirs (fs/path root "01 Plan" "_data" "sub"))
      (spit (str (fs/path tmp "docs" "adr" "0001.md")) "# ADR 0001\n\n## Decision\n\nUse parser.\n")
      (spit (str (fs/path tmp "src" "core.rs")) "pub fn main() {}\n")
      (spit (str (fs/path root "01 Plan" "c++_abi.md"))
            "---\nid: cpp-abi\nstate: approved\n---\n\n# C++ ABI\n\n## Desired state\n\nABI holds.\n\n## Transition\n\nUpdate header.\n")
      ;; `_data` fixtures are excluded as link sources (even with broken links) but valid as link targets
      (spit (str (fs/path root "01 Plan" "_data" "raw.md"))
            "# Raw dump\n\nSee [ignored broken](does-not-exist.md#nope).\n")
      (spit (str (fs/path root "01 Plan" "_data" "README.md"))
            "# Data index\n\n## Inventory snapshot\n\nDetails.\n")
      (spit (str (fs/path root "README.md"))
            "# Plans\n\n- [01 Plan](<01 Plan/_0-overview.md#desired-state>)\n- [External](https://example.com/missing)\n")
      (spit (str (fs/path root "01 Plan" "_1-decisions.md"))
            (str "# Decisions\n\n"
                 "## Boundaries & cross-plan order\n\nRationale.\n\n"
                 "## Before → After\n\nDelta.\n\n"
                 "## Stage 1–2 parsing: @withfig/autocomplete\n\nParser notes.\n\n"
                 "## Optional CLI (`plans`)\n\nCLI notes.\n\n"
                 "<a id=\"custom-anchor\"></a>\n\n"
                 "### Check\n\nFirst check.\n\n"
                 "### Check 1\n\nLiteral numbered check.\n\n"
                 "### Check\n\nSecond check collides with Check 1 and becomes check-2.\n"))
      (write-node root "01 Plan" "_0-overview"
                  {:state "approved" :needs ["leaf" "cpp-abi"]}
                  {:body (str "# Plan 01\n\n"
                              "Summary with [self](#desired-state) and [external](https://example.com/404).\n\n"
                              "- [Angle leaf](<01 Domain/01 Leaf.md#desired-state>)\n"
                              "- [Encoded leaf](01%20Domain/01%20Leaf.md#desired-state)\n"
                              "- [Plus filename](c++_abi.md#desired-state)\n"
                              "- [Ampersand slug](_1-decisions.md#boundaries--cross-plan-order)\n"
                              "- [Arrow slug](_1-decisions.md#before--after)\n"
                              "- [En-dash and punct slug](_1-decisions.md#stage-12-parsing-withfigautocomplete)\n"
                              "- [Inline code heading](_1-decisions.md#optional-cli-plans)\n"
                              "- [HTML anchor](_1-decisions.md#custom-anchor)\n"
                              "- [First dup](_1-decisions.md#check)\n"
                              "- [Literal dup](_1-decisions.md#check-1)\n"
                              "- [Collision-safe dup](_1-decisions.md#check-2)\n"
                              "- [Data dir](_data/)\n"
                              "- [Data dir README anchor](_data/#inventory-snapshot)\n"
                              "- [Data file target](_data/raw.md#raw-dump)\n"
                              "- [Repo ADR](../../docs/adr/0001.md#decision)\n"
                              "- [Repo source lines](../../src/core.rs#L10-L25)\n"
                              "- [Mailto](mailto:dev@example.com) and [Proto-rel](//example.com/x)\n\n"
                              "Inline code `[fake](missing.md#nope)` is ignored.\n\n"
                              "<!-- [commented](missing.md#nope) -->\n\n"
                              "```markdown\n"
                              "[fenced-3](missing.md#nope)\n"
                              "```\n\n"
                              "````markdown\n"
                              "```diff\n-a\n+b\n```\n"
                              "[fenced-4](missing.md#nope)\n"
                              "````\n\n"
                              "~~~markdown\n"
                              "[tilde-fenced](missing.md#nope)\n"
                              "~~~\n\n"
                              "## Non-Goals\n\nOut of scope.\n\n"
                              "## Desired state\n\nAll links valid.\n\n"
                              "### Check\n\nRun `plans check --strict`.\n")})
      (write-node root "01 Plan/01 Domain" "01 Leaf"
                  {:state "approved"}
                  {:body (str "# Leaf\n\n"
                              "See [Sibling](<../../02 Sibling plan/_0-overview.md#desired-state>).\n\n"
                              "## Desired state\n\nWorks.\n\n"
                              "## Transition\n\nImplement.\n")})
      (write-overview root "02 Sibling plan" {:state "approved" :needs ["sib-leaf"]}
                      {:title "Sibling plan"})
      (write-node root "02 Sibling plan" "01 Sib leaf" {:state "approved"})

      (is (= [0 "" ""] (run-cmd root "check")))
      (is (= [0 "" ""] (run-cmd root "check" ["--strict"])))
      (let [[code parsed err] (check-json root "--strict")]
        (is (= 0 code))
        (is (= "" err))
        (is (true? (:ok parsed)))
        (is (empty? (:warnings parsed))))
      (finally
        (fs/delete-tree tmp))))

  ;; 2. Broken links, broken anchors, line numbers, plan-filter scoping, strict exit, and non-blocking other commands
  (let [tmp (fs/create-temp-dir {:prefix "plans-links-broken-"})
        root (fs/path tmp "plans")]
    (try
      (fs/create-dirs (fs/path tmp "src"))
      (fs/create-dirs (fs/path root "alpha" "_data" "empty-dir"))
      (spit (str (fs/path tmp "src" "core.rs")) "pub fn main() {}\n")
      (spit (str (fs/path root "alpha" "_1-decisions.md"))
            "# Decisions\n\n<!-- <a id=\"hidden-anchor\"></a> -->\n\n## Real heading\n\nBody.\n")
      ;; Line numbers in alpha/_0-overview.md:
      ;; 1: ---
      ;; 2: state: approved
      ;; 3: needs: [step]
      ;; 4: ---
      ;; 5:
      ;; 6: # Alpha
      ;; 7:
      ;; 8: Summary [missing](missing.md).
      ;; 9: Bad [self](#no-such-self).
      ;; 10: Bad [adr](_1-decisions.md#hidden-anchor).
      ;; 11: Bad [source](../../src/core.rs#not-a-line).
      ;; 12: Bad [dir](_data/empty-dir/#nope).
      ;; 13: Bad [pct](bad%ZZ.md).
      (write-node root "alpha" "_0-overview"
                  {:state "approved" :needs ["step"]}
                  {:body (str "# Alpha\n\n"
                              "Summary [missing](missing.md).\n"
                              "Bad [self](#no-such-self).\n"
                              "Bad [adr](_1-decisions.md#hidden-anchor).\n"
                              "Bad [source](../../src/core.rs#not-a-line).\n"
                              "Bad [dir](_data/empty-dir/#nope).\n"
                              "Bad [pct](bad%ZZ.md).\n\n"
                              "## Non-Goals\n\nNone.\n\n"
                              "## Desired state\n\nDone.\n\n"
                              "### Check\n\nVerify.\n")})
      (write-node root "alpha" "01 Step" {:state "approved"})
      ;; Second plan with its own broken link to test positional plan-filter scoping
      (write-node root "beta" "_0-overview"
                  {:state "approved" :needs ["b-step"]}
                  {:body (str "# Beta\n\n"
                              "Summary [other missing](nope.md).\n\n"
                              "## Non-Goals\n\nNone.\n\n"
                              "## Desired state\n\nDone.\n\n"
                              "### Check\n\nVerify.\n")})
      (write-node root "beta" "01 B step" {:state "approved"})

      ;; Non-strict `plans check alpha`: exit 0, warnings on stderr with exact line numbers, beta excluded
      (let [[code out err] (run-cmd root "check" ["alpha"])]
        (is (= 0 code))
        (is (= "" out))
        (is (str/includes? err "warning: alpha/_0-overview.md: line 8: broken relative link `missing.md`"))
        (is (str/includes? err "warning: alpha/_0-overview.md: line 9: broken heading anchor `#no-such-self`"))
        (is (str/includes? err "warning: alpha/_0-overview.md: line 10: broken heading anchor `#hidden-anchor`"))
        (is (str/includes? err "warning: alpha/_0-overview.md: line 11: broken anchor `#not-a-line` on non-Markdown target"))
        (is (str/includes? err "warning: alpha/_0-overview.md: line 12: broken anchor `#nope` on non-Markdown target"))
        (is (str/includes? err "warning: alpha/_0-overview.md: line 13: broken relative link `bad%ZZ.md`"))
        (is (not (str/includes? err "beta/_0-overview.md"))))

      ;; JSON + `--strict`: exit 1, :ok false, structured codes and lines
      (let [[code parsed err] (check-json root "alpha" "--strict")
            by-line (into {} (map (juxt :line :code)) (:warnings parsed))]
        (is (= 1 code))
        (is (= "" err))
        (is (false? (:ok parsed)))
        (is (empty? (:errors parsed)))
        (is (= {8 "broken-link"
                9 "broken-anchor"
                10 "broken-anchor"
                11 "broken-anchor"
                12 "broken-anchor"
                13 "broken-link"}
               by-line)))

      ;; Unfiltered `plans check --strict` includes beta's broken link too
      (let [[code parsed _] (check-json root "--strict")
            wheres (set (map :where (:warnings parsed)))]
        (is (= 1 code))
        (is (= #{"alpha/_0-overview.md" "beta/_0-overview.md"} wheres)))

      ;; `ready`, `status`, and `graph` are never blocked by broken Markdown links
      (doseq [cmd ["ready" "status" "graph"]]
        (let [[code out err] (run-cmd root cmd ["alpha"])]
          (is (= 0 code) (str cmd " should succeed even with broken Markdown links"))
          (is (= "" err) (str cmd " should emit empty stderr"))
          (is (not (str/blank? out)) (str cmd " should emit normal stdout"))))

      ;; Packaged CLI subprocess check when PLANS_BIN is available (verifies bundled `cmark-gfm`)
      (when-let [plans-bin (System/getenv "PLANS_BIN")]
        (let [res (p/shell {:out :string :err :string :continue true}
                           plans-bin "check" "alpha" "--strict" "--plans" (str root))]
          (is (= 1 (:exit res)))
          (is (str/includes? (:err res) "broken relative link `missing.md`"))))
      (finally
        (fs/delete-tree tmp)))))
