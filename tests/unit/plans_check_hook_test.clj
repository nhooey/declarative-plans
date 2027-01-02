(ns plans-check-hook-test
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [plans :as plans]))

(def missing-finding {:where "p/a.md" :code "missing-link" :message "`needs` names `gone`, which has no node"})
(def other-finding {:where "p/b.md" :code "schema" :message "`state`: missing required key"})

(deftest choice-logic
  (is (= [["p/a.md: `needs` names `gone`, which has no node"] []]
         (plans/hook-choose [missing-finding other-finding] "p/a.md" #{})))
  (let [later {:where "p/c.md" :code "missing-title" :message "missing `# Title` heading"}]
    (is (= [[] ["p/c.md: missing `# Title` heading"]]
           (plans/hook-choose [other-finding later] "p/a.md" #{(plans/format-problem other-finding)}))))
  (let [cycle {:code "cycle" :nodes ["gating/a" "gating/b"] :message "`needs` cycle: a → b → a"}]
    (is (true? (plans/hook-names-file? cycle "gating/b.md")))
    (is (false? (plans/hook-names-file? cycle "p/b.md")))
    (is (false? (plans/hook-names-file? {:where "p/ab.md" :message "bad"} "p/a.md"))))
  (is (= #{(plans/format-problem other-finding)}
         (plans/hook-remembered [other-finding]
                                #{(plans/format-problem missing-finding) (plans/format-problem other-finding)}
                                [])))
  (is (= "custom-id"
         (plans/hook-extract-explicit-id "---\nid: custom-id\nstate: proposed\n---\n")))
  (is (true? (plans/readme-file? "readme.md")))
  (is (true? (plans/readme-file? "some-plan/README.md")))
  (is (true? (plans/readme-file? "some-plan/01 Domain/ReadMe.MD")))
  (is (false? (plans/readme-file? "some-plan/01 Goal.md")))
  (is (true? (plans/decisions-file? "some-plan/_1-decisions.md")))
  (is (true? (plans/decisions-file? "some-plan/01 Domain/_2-Decisions.md")))
  (is (false? (plans/decisions-file? "some-plan/decisions.md")))
  (is (true? (plans/data-path? "some-plan/_data/inventory.md")))
  (is (true? (plans/data-path? "some-plan/01 Domain/_data/sub/notes.md")))
  (is (true? (plans/data-path? "some-plan/data/raw.md")))
  (is (not (plans/data-path? "some-plan/data.md")))
  (is (not (plans/data-path? "data/node.md")))
  (is (true? (plans/hook-non-node-path? "README.md")))
  (is (true? (plans/hook-non-node-path? "some-plan/_1-decisions.md")))
  (is (true? (plans/hook-non-node-path? "some-plan/_data/snapshot.md")))
  (is (false? (plans/hook-non-node-path? "some-plan/_0-overview.md")))
  (is (false? (plans/hook-non-node-path? "_1-decisions.md")))
  (is (= "p/goal" (plans/hook-derive-full-id "p/_0-overview.md")))
  (is (= "p/goal" (plans/hook-derive-full-id "p/goal.md")))
  (is (= "p/standalone-plans-cli-goal" (plans/hook-derive-full-id "p/01 Standalone plans CLI/_0-overview.md")))
  (is (= "p/a-b-goal" (plans/hook-derive-full-id "p/a/b/_0-overview.md")))
  (is (= "p/custom-goal" (plans/hook-derive-full-id "p/01 Core/_0-overview.md" "custom-goal")))
  (let [overview-cycle {:code "cycle"
                        :nodes ["p/goal" "p/core-goal"]
                        :message "`needs` cycle: goal → core-goal → goal"}]
    (is (true? (plans/hook-names-file? overview-cycle "p/_0-overview.md")))
    (is (true? (plans/hook-names-file? overview-cycle "p/01 Core/_0-overview.md")))))

(deftest resolve-hook-target-anchoring-and-shortest-suffix
  ;; Anchored against CLAUDE_PROJECT_DIR
  (is (= {:root "/tmp/plans/repo" :folder "plans" :rest "p1/node.md"}
         (plans/resolve-hook-target "/tmp/plans/repo/plans/p1/node.md" "plans" "/tmp/plans/repo" "/tmp")))
  ;; Plan named `plans` inside `plans/` anchored against CLAUDE_PROJECT_DIR
  (is (= {:root "/tmp/repo" :folder "plans" :rest "plans/node.md"}
         (plans/resolve-hook-target "/tmp/repo/plans/plans/node.md" "plans" "/tmp/repo" "/tmp")))
  ;; Ancestor directory sharing the plan root name without CLAUDE_PROJECT_DIR uses shortest-suffix match
  (is (= {:root "/tmp/plans/repo" :folder "plans" :rest "p1/node.md"}
         (plans/resolve-hook-target "/tmp/plans/repo/plans/p1/node.md" "plans" nil "/tmp")))
  ;; Nested custom plan root with ancestor sharing name
  (is (= {:root "/tmp/agents/plans/repo" :folder "agents/plans" :rest "p1/node.md"}
         (plans/resolve-hook-target "/tmp/agents/plans/repo/agents/plans/p1/node.md" "agents/plans" nil "/tmp")))
  ;; Relative file_path resolved against cwd
  (is (= {:root "/tmp/repo" :folder "plans" :rest "p1/node.md"}
         (plans/resolve-hook-target "plans/p1/node.md" "plans" "/tmp/repo" "/tmp/repo")))
  ;; Non-markdown or outside plan root returns nil
  (is (nil? (plans/resolve-hook-target "/tmp/repo/plans/p1/node.clj" "plans" "/tmp/repo" "/tmp")))
  (is (nil? (plans/resolve-hook-target "/tmp/repo/docs/notes.md" "plans" "/tmp/repo" "/tmp"))))

(defn- with-e2e [f]
  (let [tmp (fs/canonicalize (fs/create-temp-dir {:prefix "plans-hook-test-"}))
        home (fs/path tmp "home")
        data (fs/path tmp "data")
        project (fs/path tmp "project")
        plans-dir (fs/path project "plans")]
    (try
      (fs/create-dirs home)
      (fs/create-dirs plans-dir)
      (f {:tmp tmp :home home :data data :project project :plans plans-dir})
      (finally
        (fs/delete-tree tmp)))))

(defn- write-raw-node [plans-dir rel meta-map]
  (let [full-meta (merge {"state" "approved"} meta-map)
        path (fs/path plans-dir rel)]
    (fs/create-dirs (fs/parent path))
    (spit (str path)
          (str "---\n"
               (apply str (for [[k v] full-meta] (str k ": " v "\n")))
               "---\n\n# Node\n\n## Desired state\n\nInvariant.\n"))
    path))

(defn- run-hook [{:keys [home data project]} path & {:keys [session tool include-project? path-key]
                                                    :or {session "s1" tool "Write" include-project? true path-key :file_path}}]
  (let [event {:session_id session
               :hook_event_name "PostToolUse"
               :tool_name tool
               :tool_input {path-key (str path) :content "x"}}
        in-rdr (java.io.StringReader. (json/generate-string event))
        out (java.io.StringWriter.)
        err (java.io.StringWriter.)
        code (binding [*in* in-rdr
                       *out* out
                       *err* err]
               (plans/run-hook {:home (str home)
                                :project-dir (when include-project? (str project))
                                :plugin-data (str data)
                                :cwd (str project)}))]
    (is (= 0 code))
    (is (= "" (str err)))
    (str out)))

(defn- hook-context [out]
  (let [parsed (json/parse-string out true)
        ho (:hookSpecificOutput parsed)]
    (is (= "PostToolUse" (:hookEventName ho)))
    (:additionalContext ho)))

(deftest end-to-end-hook
  (with-e2e
    (fn [{:keys [plans] :as env}]
      (let [path (write-raw-node plans "p/child.md" {"needs" "[nowhere]"})
            text (hook-context (run-hook env path :tool "Edit"))]
        (is (str/includes? text "p/child.md: `needs` names `nowhere`, which has no node"))
        (is (str/includes? text "plans/p/child.md"))
        (is (str/includes? text "software-design-declarative-plan-graph")))))
  (with-e2e
    (fn [{:keys [plans] :as env}]
      (write-raw-node plans "p/01 Core/parent.md" {"state" "implemented"})
      (let [path (write-raw-node plans "p/01 Core/child.md" {"needs" "[parent]"})]
        (is (= "" (run-hook env path))))))
  (with-e2e
    (fn [{:keys [project plans] :as env}]
      (write-raw-node plans "p/child.md" {"needs" "[nowhere]"})
      (doseq [outside [(fs/path project "docs" "notes.md")
                       (fs/path project "plans.clj")]]
        (is (= "" (run-hook env outside))))
      (doseq [ignored [(fs/path plans "readme.md")
                       (fs/path plans "README.md")
                       (fs/path plans "some-plan" "readme.md")
                       (fs/path plans "some-plan" "01 Domain" "readme.md")
                       (fs/path plans "some-plan" "_1-decisions.md")
                       (fs/path plans "some-plan" "01 Domain" "_2-decisions.md")
                       (fs/path plans "some-plan" "_data" "raw.md")
                       (fs/path plans "some-plan" "01 Domain" "data" "legacy.md")]]
        (is (= "" (run-hook env ignored))))
      (is (not= "" (run-hook env (fs/path plans "p" "child.md"))))))
  (with-e2e
    (fn [{:keys [plans] :as env}]
      (write-raw-node plans "p/broken.md" {"needs" "[gone]"})
      (write-raw-node plans "p/parent.md" {"state" "implemented"})
      (let [first-node (write-raw-node plans "p/first.md" {"needs" "[parent]"})]
        (is (str/includes? (hook-context (run-hook env first-node)) "p/broken.md: `needs` names `gone`"))
        (is (= "" (run-hook env first-node)))
        (is (= "" (run-hook env (write-raw-node plans "p/second.md" {"needs" "[parent]"}))))
        (let [own (hook-context (run-hook env (write-raw-node plans "p/third.md" {"needs" "[missing]"})))]
          (is (not (str/includes? own "broken.md"))))
        (is (str/includes? (hook-context (run-hook env first-node :session "s2")) "broken.md")))))
  (with-e2e
    (fn [{:keys [project] :as env}]
      (let [prefs (fs/path project ".agents" "skills" "software-design-declarative-plan-graph.preferences.md")
            custom-plans (fs/path project "docs" "plans")]
        (fs/create-dirs (fs/parent prefs))
        (spit (str prefs) "- Plan root: `docs/plans/`\n")
        (fs/create-dirs custom-plans)
        (let [path (write-raw-node custom-plans "p/x.md" {"needs" "[gone]"})]
          (is (str/includes? (hook-context (run-hook env path)) "docs/plans/p/x.md"))
          (is (= "" (run-hook env (fs/path project "plans" "p" "y.md"))))))))
  ;; Ancestor directory sharing the plan root name (`.../plans/repo/plans/p1/node.md`)
  (let [tmp (fs/canonicalize (fs/create-temp-dir {:prefix "plans-hook-ancestor-test-"}))
        home (fs/path tmp "home")
        data (fs/path tmp "data")
        project (fs/path tmp "plans" "repo")
        plans-dir (fs/path project "plans")]
    (try
      (fs/create-dirs home)
      (fs/create-dirs plans-dir)
      (let [path (write-raw-node plans-dir "p1/node.md" {"needs" "[gone]"})
            env {:home home :data data :project project}
            text-with-proj (hook-context (run-hook env path :session "a1" :include-project? true))
            text-no-proj (hook-context (run-hook env path :session "a2" :include-project? false))]
        (is (str/includes? text-with-proj "plans/p1/node.md"))
        (is (str/includes? text-with-proj "p1/node.md: `needs` names `gone`"))
        (is (str/includes? text-no-proj "plans/p1/node.md"))
        (is (str/includes? text-no-proj "p1/node.md: `needs` names `gone`"))
        ;; Packaged `plans-check-hook` subprocess check when PLANS_CHECK_HOOK_BIN is available
        (when-let [hook-bin (System/getenv "PLANS_CHECK_HOOK_BIN")]
          (let [event {:session_id "a3"
                       :hook_event_name "PostToolUse"
                       :tool_name "Edit"
                       :tool_input {:file_path (str path) :content "x"}}
                res (p/shell {:in (json/generate-string event)
                              :out :string
                              :err :string
                              :env {"PATH" (System/getenv "PATH")
                                    "HOME" (str home)
                                    "CLAUDE_PLUGIN_DATA" (str data)
                                    "CLAUDE_PROJECT_DIR" (str project)}}
                             hook-bin)
                text-bin (hook-context (:out res))]
            (is (= 0 (:exit res)))
            (is (= "" (:err res)))
            (is (str/includes? text-bin "plans/p1/node.md"))
            (is (str/includes? text-bin "p1/node.md: `needs` names `gone`")))))
      (finally
        (fs/delete-tree tmp)))))

(deftest hook-extract-file-path-supports-multiple-harnesses
  (is (= "/repo/plans/p/a.md"
         (plans/hook-extract-file-path {"tool_input" {"file_path" "/repo/plans/p/a.md"}})))
  (is (= "/repo/plans/p/a.md"
         (plans/hook-extract-file-path {"tool_input" {"Path" "/repo/plans/p/a.md"}})))
  (is (= "/repo/plans/p/a.md"
         (plans/hook-extract-file-path {"tool_input" {"path" "/repo/plans/p/a.md"}})))
  (is (= "/repo/plans/p/first.md"
         (plans/hook-extract-file-path {"tool_input" {"file_path" "/repo/plans/p/first.md"
                                                      "Path" "/repo/plans/p/second.md"
                                                      "path" "/repo/plans/p/third.md"}})))
  (is (= "/repo/plans/p/fallback.md"
         (plans/hook-extract-file-path {"tool_input" {"file_path" "" "Path" "/repo/plans/p/fallback.md"}})))
  (is (nil? (plans/hook-extract-file-path {"tool_input" {"content" "only content"}})))
  (is (nil? (plans/hook-extract-file-path nil)))

  ;; End-to-end hook execution with Antigravity `Path` and generic `path` payloads
  (with-e2e
    (fn [{:keys [plans] :as env}]
      (let [node (write-raw-node plans "p/broken.md" {"needs" "[missing]"})
            text-antigravity (hook-context (run-hook env node :session "ag1" :tool "edit_file" :path-key :Path :include-project? false))
            text-generic (hook-context (run-hook env node :session "gen1" :tool "write" :path-key :path :include-project? false))]
        (is (str/includes? text-antigravity "p/broken.md: `needs` names `missing`, which has no node"))
        (is (str/includes? text-antigravity "plans/p/broken.md"))
        (is (str/includes? text-generic "p/broken.md: `needs` names `missing`, which has no node"))
        (is (str/includes? text-generic "plans/p/broken.md"))))))

(defn- substitute-placeholders [v file-path project-dir]
  (cond
    (string? v) (-> v
                    (str/replace "__FILE_PATH__" (str file-path))
                    (str/replace "__PROJECT_DIR__" (str project-dir)))
    (map? v) (into {} (map (fn [[k val]] [k (substitute-placeholders val file-path project-dir)])) v)
    (vector? v) (mapv #(substitute-placeholders % file-path project-dir) v)
    :else v))

(defn- run-raw-hook-event [{:keys [home data project]} event & {:keys [include-project? cwd]}]
  (let [in-rdr (java.io.StringReader. (json/generate-string event))
        out (java.io.StringWriter.)
        err (java.io.StringWriter.)
        code (binding [*in* in-rdr
                       *out* out
                       *err* err]
               (plans/run-hook {:home (str home)
                                :project-dir (when include-project? (str project))
                                :plugin-data (str data)
                                :cwd (str (or cwd project))}))]
    (is (= 0 code))
    (is (= "" (str err)))
    (str out)))

(deftest agent-harness-specs-post-tool-use-envelopes
  (let [fixture-path (fs/path ".." "fixtures" "agent-harness-specs" "post-tool-use-envelopes.json")
        fixture (json/parse-string (slurp (str fixture-path)))]
    (is (= 1 (get fixture "schema_version")))
    (is (= "tool.after_execute" (get fixture "canonical_event")))
    (doseq [[harness spec] (get fixture "harnesses")]
      (with-e2e
        (fn [{:keys [plans project] :as env}]
          (let [node (write-raw-node plans "p/broken.md" {"needs" "[missing]"})
                event (substitute-placeholders (get spec "sample_event") node project)
                out (run-raw-hook-event env event :include-project? (= harness "claude-code") :cwd "/tmp")
                parsed (json/parse-string out true)
                expected-shape (get spec "output_shape")]
            (is (= (str node) (plans/hook-extract-file-path event))
                (str harness " file_path extraction"))
            (is (some? (plans/hook-extract-session-id event))
                (str harness " session_id extraction"))
            (case expected-shape
              "hookSpecificOutput"
              (let [ho (:hookSpecificOutput parsed)]
                (is (= "PostToolUse" (:hookEventName ho)) (str harness " hookEventName"))
                (is (str/includes? (:additionalContext ho) "p/broken.md: `needs` names `missing`")
                    (str harness " additionalContext")))

              "overwriteResult"
              (let [res (:overwriteResult parsed)]
                (is (string? res) (str harness " overwriteResult"))
                (is (str/starts-with? res "File updated.\n\n")
                    (str harness " read-modify-write preserves original result"))
                (is (str/includes? res "p/broken.md: `needs` names `missing`")
                    (str harness " overwriteResult includes findings")))

              "additional_context"
              (let [ctx (:additional_context parsed)]
                (is (string? ctx) (str harness " additional_context"))
                (is (str/includes? ctx "p/broken.md: `needs` names `missing`")
                    (str harness " additional_context includes findings"))))))))

    ;; Antigravity blind overwriteResult when `result` is omitted
    (is (= {:overwriteResult "Plans check warning"}
           (plans/hook-output "Plans check warning"
                              {"hookEventName" "PostToolUse"
                               "conversationId" "agy-1"
                               "toolCall" {"name" "edit_file" "args" {"Path" "/repo/plans/p/a.md"}}})))))
