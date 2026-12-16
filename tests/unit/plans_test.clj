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
                      (if (sequential? v)
                        (str kname ": [" (str/join ", " v) "]")
                        (str kname ": " v))))
         secs (if (some? sections) sections ["Desired state" "Transition"])
         body-text (or body
                       (str (when heading (str "# " heading "\n\n"))
                            (str/join "\n\n" (map #(str "## " % "\n\nDetails.") secs))))
         content (str (str/join "\n" (concat ["---"] fm-lines ["---" "" body-text])) "\n")
         target (fs/path root folder (str filename ".md"))]
     (fs/create-dirs (fs/parent target))
     (spit (str target) content)
     target)))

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

(deftest valid-domain-first-graph-checks-clean
  (with-temp-plan
    (fn [root]
      (write-node root "skills/01 Core" "01 Skill lists"
                  {:state "implemented" :touches ["skills/"]}
                  {:sections ["Observed state" "Desired state" "Transition"]})
      (write-node root "skills/01 Core" "02 Lock wave"
                  {:state "approved" :needs ["skill-lists"] :touches ["flake.lock"]})
      (write-node root "skills/01 Core" "Uniform skills"
                  {:state "approved" :needs ["skill-lists" "lock-wave"]}
                  {:sections ["Desired state"]})
      (is (= [0 "" ""] (run-cmd root "check"))))))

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
      (is (= [0 "" ""] (run-cmd root "check")))
      (is (= [0 "" ""] (run-cmd root "check" ["plan-b"])))))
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
        (write-node plans-dir "p" "stale-node"
                    {:state "approved" :observed-commit sha :touches ["tracked.txt"]}
                    {:sections ["Observed state" "Desired state"]})
        (write-node plans-dir "p" "fresh-node"
                    {:state "approved" :observed-commit sha :touches ["untouched.txt"]}
                    {:sections ["Observed state" "Desired state"]})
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
        ;; goal-only is excluded, t1 + t2 in wave 1, t3 in wave 2, t4 in conflicts
        (is (= [["t1" "t2"] ["t3"]]
               (mapv #(mapv :slug %) (:waves parsed))))
        (is (= ["t4-conflict-ip"]
               (mapv :slug (:conflicts parsed)))))
      (let [[code out _] (run-cmd root "ready" ["p"])]
        (is (= 0 code))
        (is (str/includes? out "Wave 1 (parallel):"))
        (is (str/includes? out "Wave 2 (parallel):"))
        (is (str/includes? out "Conflicting with in-progress:"))
        (is (not (str/includes? out "goal-only")))))))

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
      (is (= [0 "" ""] (run-cmd root "check" ["overhaul"])))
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
      (is (= [0 "" ""] (run-cmd root "check"))))))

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
      (is (= [0 "" ""] (run-cmd root "check")))
      (let [[code out _] (run-cmd root "ready" ["p"])]
        (is (= 0 code))
        (is (str/includes? out "custom-stable-id"))))))

(deftest cli-arg-parsing-defaults-and-errors
  (is (= {:command "check" :plan-filter nil :open-only? false :stale? false :json? false :format "mermaid" :plans nil :dirs []}
         (plans/parse-args ["check"])))
  (is (= {:command "status" :plan-filter "my-plan" :open-only? true :stale? true :json? true :format "mermaid" :plans "custom/plans" :dirs []}
         (plans/parse-args ["status" "my-plan" "--open" "--stale" "--json" "--plans" "custom/plans"])))
  (is (= {:command "graph" :plan-filter "my-plan" :open-only? false :stale? false :json? false :format "dot" :plans nil :dirs []}
         (plans/parse-args ["graph" "my-plan" "--format" "dot"])))
  (is (= {:command "check" :plan-filter nil :open-only? false :stale? false :json? false :format "mermaid" :plans nil :dirs ["/tmp/repo"]}
         (plans/parse-args ["-C" "/tmp/repo" "check"])))
  (is (= {:command "ready" :plan-filter "p" :open-only? false :stale? false :json? true :format "mermaid" :plans "agents/plans" :dirs ["/tmp/a" "sub"]}
         (plans/parse-args ["-C" "/tmp/a" "-Csub" "ready" "p" "--plans" "agents/plans" "--json"])))
  (is (= {:command "status" :plan-filter nil :open-only? false :stale? false :json? false :format "mermaid" :plans nil :dirs ["/tmp/repo"]}
         (plans/parse-args ["status" "-C" "/tmp/repo"])))
  (is (:help (plans/parse-args ["--help"])))
  (is (:help (plans/parse-args ["-C" "/tmp/repo" "--help"])))
  (is (:error (plans/parse-args ["-C"])))
  (is (:error (plans/parse-args ["check" "-C"])))
  (is (:error (plans/parse-args ["-C" "" "check"])))
  (is (:error (plans/parse-args ["check" "--plans" ""])))
  (is (:error (plans/parse-args ["unknown"])))
  (is (:error (plans/parse-args ["check" "--open"])))
  (is (:error (plans/parse-args ["ready" "--stale"])))
  (is (:error (plans/parse-args ["graph" "--json"])))
  (is (:error (plans/parse-args ["graph" "--format" "svg"])))
  (is (:error (plans/parse-args ["check" "--bogus"]))))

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
              code (binding [*out* out]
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
      (is (= [0 "" ""] (run-cmd root "check")))))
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
      (is (= [0 "" ""] (run-cmd root "check")))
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
      (is (= [0 "" ""] (run-cmd root "check")))
      (is (= [0 "" ""] (run-cmd root "check" ["Composable CLI wrappers"])))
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
      (is (= [0 "" ""] (run-raw "-C" (str repo) "check")))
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
      (is (= [0 "" ""] (run-raw "-C" (str repo) "-C" "nested/sub" "-C" "../.." "check")))
      (is (= [0 "" ""] (run-raw "-C" (str nested) "-C" (str repo) "check")))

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
      (is (= [0 "" ""] (run-cmd root "check")))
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
