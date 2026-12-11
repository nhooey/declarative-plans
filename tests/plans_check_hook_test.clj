(ns plans-check-hook-test
  (:require [babashka.fs :as fs]
            [babashka.process :as p]
            [cheshire.core :as json]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [plans-check-hook :as hook]))

(def hook-script
  (str (fs/canonicalize "../scripts/plans-check-hook.sh")))

(def missing-finding {:where "p/a.md" :code "missing-link" :message "`needs` names `gone`, which has no node"})
(def other-finding {:where "p/b.md" :code "schema" :message "`state`: missing required key"})

(deftest choice-logic
  (is (= [["p/a.md: `needs` names `gone`, which has no node"] []]
         (hook/choose [missing-finding other-finding] "p/a.md" #{})))
  (let [later {:where "p/c.md" :code "missing-title" :message "missing `# Title` heading"}]
    (is (= [[] ["p/c.md: missing `# Title` heading"]]
           (hook/choose [other-finding later] "p/a.md" #{(hook/format-finding other-finding)}))))
  (let [cycle {:code "cycle" :nodes ["gating/a" "gating/b"] :message "`needs` cycle: a → b → a"}]
    (is (true? (hook/names-file cycle "gating/b.md")))
    (is (false? (hook/names-file cycle "p/b.md")))
    (is (false? (hook/names-file {:where "p/ab.md" :message "bad"} "p/a.md"))))
  (is (= #{(hook/format-finding other-finding)}
         (hook/remembered [other-finding]
                          #{(hook/format-finding missing-finding) (hook/format-finding other-finding)}
                          [])))
  (is (= "custom-id"
         (hook/extract-explicit-id "---\nid: custom-id\nstate: proposed\n---\n")))
  (is (true? (hook/readme-file? "readme.md")))
  (is (true? (hook/readme-file? "some-plan/README.md")))
  (is (true? (hook/readme-file? "some-plan/01 Domain/ReadMe.MD")))
  (is (false? (hook/readme-file? "some-plan/01 Goal.md")))
  (is (true? (hook/decisions-file? "some-plan/_1-decisions.md")))
  (is (true? (hook/decisions-file? "some-plan/01 Domain/_2-Decisions.md")))
  (is (false? (hook/decisions-file? "some-plan/decisions.md")))
  (is (true? (hook/data-path? "some-plan/_data/inventory.md")))
  (is (true? (hook/data-path? "some-plan/01 Domain/_data/sub/notes.md")))
  (is (true? (hook/data-path? "some-plan/data/raw.md")))
  (is (not (hook/data-path? "some-plan/data.md")))
  (is (not (hook/data-path? "data/node.md")))
  (is (true? (hook/non-node-path? "README.md")))
  (is (true? (hook/non-node-path? "some-plan/_1-decisions.md")))
  (is (true? (hook/non-node-path? "some-plan/_data/snapshot.md")))
  (is (false? (hook/non-node-path? "some-plan/_0-overview.md")))
  (is (false? (hook/non-node-path? "_1-decisions.md")))
  (is (= "p/goal" (hook/derive-full-id "p/_0-overview.md")))
  (is (= "p/goal" (hook/derive-full-id "p/goal.md")))
  (is (= "p/standalone-plans-cli-goal" (hook/derive-full-id "p/01 Standalone plans CLI/_0-overview.md")))
  (is (= "p/a-b-goal" (hook/derive-full-id "p/a/b/_0-overview.md")))
  (is (= "p/custom-goal" (hook/derive-full-id "p/01 Core/_0-overview.md" "custom-goal")))
  (let [overview-cycle {:code "cycle"
                        :nodes ["p/goal" "p/core-goal"]
                        :message "`needs` cycle: goal → core-goal → goal"}]
    (is (true? (hook/names-file overview-cycle "p/_0-overview.md")))
    (is (true? (hook/names-file overview-cycle "p/01 Core/_0-overview.md")))))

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

(defn- run-hook [{:keys [home data project]} path & {:keys [session tool path-env]
                                                    :or {session "s1" tool "Write" path-env (System/getenv "PATH")}}]
  (let [event {:session_id session
               :hook_event_name "PostToolUse"
               :tool_name tool
               :tool_input {:file_path (str path) :content "x"}}
        env (cond-> {"PATH" path-env
                     "HOME" (str home)
                     "CLAUDE_PLUGIN_DATA" (str data)
                     "CLAUDE_PROJECT_DIR" (str project)}
              (System/getenv "PLANS_BIN")
              (assoc "PLANS_BIN" (System/getenv "PLANS_BIN")))
        res (p/shell {:in (json/generate-string event)
                      :out :string
                      :err :string
                      :env env}
                     "bash" hook-script)]
    (is (= 0 (:exit res)))
    (is (= "" (:err res)))
    (:out res)))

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
    (fn [{:keys [tmp project plans] :as env}]
      (let [stub (fs/path tmp "bin")
            marker (fs/path tmp "ran")]
        (fs/create-dirs stub)
        (spit (str (fs/path stub "bb")) (str "#!/bin/sh\ntouch " marker "\n"))
        (fs/set-posix-file-permissions (fs/path stub "bb") "rwxr-xr-x")
        (write-raw-node plans "p/child.md" {"needs" "[nowhere]"})
        (doseq [outside [(fs/path project "docs" "notes.md")
                         (fs/path project "plans.clj")]]
          (is (= "" (run-hook env outside :path-env (str stub)))))
        (is (not (fs/exists? marker)))
        (doseq [ignored [(fs/path plans "readme.md")
                         (fs/path plans "README.md")
                         (fs/path plans "some-plan" "readme.md")
                         (fs/path plans "some-plan" "01 Domain" "readme.md")
                         (fs/path plans "some-plan" "_1-decisions.md")
                         (fs/path plans "some-plan" "01 Domain" "_2-decisions.md")
                         (fs/path plans "some-plan" "_data" "raw.md")
                         (fs/path plans "some-plan" "01 Domain" "data" "legacy.md")]]
          (is (= "" (run-hook env ignored))))
        (is (not= "" (run-hook env (fs/path plans "p" "child.md")))))))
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
          (is (= "" (run-hook env (fs/path project "plans" "p" "y.md")))))))))
