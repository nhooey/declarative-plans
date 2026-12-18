# declarative-plans

Standalone CLI (`plans`) and `PostToolUse` hook (`plans-check-hook`) for validating, inspecting, scheduling, and graphing declarative Markdown plan trees, packaged as a zero-skill leaf Nix flake.

Each plan lives in a domain-first directory under `plans/<plan>/` (or a configured plan root) with a closed six-field YAML frontmatter schema (`state`, `needs`, `touches`, `observed-commit`, `id`, `superseded-by`) and Markdown headings separating `## Observed state`, `## Desired state`, and `## Transition`.

## Commands

```bash
plans [-C <dir>] check  [plan] [--plans <dir>] [--json] [--stale] [--strict]
plans [-C <dir>] ready  [plan] [--plans <dir>] [--json]
plans [-C <dir>] status [plan] [--open] [--stale] [--plans <dir>] [--json]
plans [-C <dir>] graph  [plan] [--plans <dir>] [--format mermaid|dot] [--level plan|domain|leaf] [--direction TD|LR] [--open]
plans hook
```

| Command | Role | Key flags |
| --- | --- | --- |
| `check` | Validate schema, body sections, links, lifecycle invariants, directories-first order, cycles, and structural warnings. | `--stale`, `--strict`, `--json` |
| `ready` | Partition unblocked `approved` transitions into non-colliding parallel waves and list ready-to-close pure goals. | `--json` |
| `status` | Print open/closed totals (`ready + blocked + in-progress + proposed + closeable == open`), gate flags, and a hierarchical tree. | `--open`, `--stale`, `--json` |
| `graph` | Export a Mermaid or Graphviz DOT dependency DAG at `plan`, `domain`, or `leaf` granularity. | `--format`, `--level`, `--direction`, `--open` |
| `hook` | Run as a `PostToolUse` hook reading event JSON from stdin and reporting graph inconsistencies for edited plan nodes. | — |

### Plan root resolution

- **Precedence:** pass `--plans <dir>` explicitly, configure `- Plan root: <dir>` in `<dir>/.agents/skills/software-design-declarative-plan-graph.preferences.md`, or use the default `<dir>/plans`.
- **Working directory:** pass `-C <dir>` (repeatable, matching `git -C`) to target another repository or worktree.
- **Discovery hint:** when default `plans/` is missing, no `Plan root:` preference is configured, and `agents/plans/` exists, `plans` prints a hint pointing to `--plans agents/plans` and the preference setting.

### Structural lints and `--strict`

`plans check` reports non-breaking structural lints with `"severity": "warning"` in JSON and `warning:` lines on stderr, exiting `0` when there are zero errors unless `--strict` is passed.

| Code | Scope | Condition |
| --- | --- | --- |
| `missing-overview` | Plan directory | Plan directory has no `_0-overview.md`. |
| `missing-lead-summary` | L1 `_0-overview.md` | No summary text between `# Title` and the first `##` heading. |
| `missing-check` | L1 and L2+ `_0-overview.md` | Missing a `### Check` heading outside fenced code blocks. |
| `missing-non-goals` | L1 `_0-overview.md` | Missing a `Non-Goals` / `Non-goals` heading or bold lead-in. |
| `unwired-children` | `approved` or `in-progress` `_0-overview.md` | Non-dropped child nodes in the subtree are not transitively reachable from `needs:`. |
| `closeable-goal` | `approved` pure-goal node | All `needs:` targets are in `implemented` state. |
| `legacy-alias` | Plan tree | Deprecated legacy filenames (`goal.md`, `_2-decisions.md`, `data/`) instead of `_0-overview.md`, `_1-decisions.md`, and `_data/`. |

### Staleness (`--stale`) and cross-repo `touches:`

- **Open nodes only:** `--stale` checks git history since `observed-commit` only for open nodes (`proposed`, `approved`, `in-progress`) and skips `implemented` and `dropped` nodes.
- **Foreign repository detection:** `touches:` entries matching `<owner>/<repo>:<path>` are always skipped by `--stale`, and bare `<owner>/<repo>` entries (two segments with no `:`, `*`, or trailing `/`) are skipped when they neither exist under the repository root nor appear in local git history.
- **Local paths preserved:** single-segment paths, nested paths (`a/b/c`), globs (`src/*`), trailing-slash directories (`src/api/`), and two-segment paths present on disk or in local git history (`src/foo.rs`, `a/b`) remain subject to `--stale`.
- **Collision keys in `plans ready`:** both local paths and repo-qualified entries (`<owner>/<repo>` and `<owner>/<repo>:<path>`) act as wave collision keys, with bare `<owner>/<repo>` colliding against any `<owner>/<repo>:<path>` in the same repository.

### Closeable goals and human gates

- **Closeable goals:** `approved` pure-goal nodes (nodes without `## Transition`) whose `needs:` are all `implemented` are counted under `closeable` in `plans status` (always in JSON totals, and in the human totals line when `> 0`) and listed under `Ready to close (goals):` (`closeable-goals` in JSON) by `plans ready`.
- **Human gates:** `proposed` nodes that directly block an `approved` or `in-progress` downstream node are flagged as `[proposed, gate]` (`[goal, proposed, gate]` for pure goals) in `plans status` and carry `"gate": true` in JSON output.

### Graph granularity (`--level`, `--direction`, `--open`)

- **`--level leaf` (default):** renders every node inside directory subgraphs.
- **`--level domain`:** collapses leaves into their enclosing domain `_0-overview.md` (or domain directory / plan goal for flat plans) and lifts cross-domain and cross-plan `needs:` edges without self-loops or duplicates.
- **`--level plan`:** collapses each plan into a single node and lifts cross-plan `needs:` edges.
- **`--direction TD|LR`:** sets Mermaid `flowchart TD`/`LR` or DOT `rankdir=TB`/`LR` (`TD` default; `LR` suits domain DAGs embedded in `_0-overview.md`).
- **`--open`:** omits closed (`implemented` and `dropped`) nodes, domains, and subgraphs.

### Multi-harness `PostToolUse` hook

`plans-check-hook` (wrapping `plans hook`) reads `PostToolUse` event JSON from stdin and extracts edited file paths from `tool_input.file_path`, `tool_input.Path`, or `tool_input.path`, supporting Claude Code, Antigravity CLI, and other tool-use harnesses.

## Flake outputs

- `packages.<system>.default` / `packages.<system>.plans`: Nix-wrapped Babashka `plans` CLI with pinned Clojars JARs and zero runtime downloads.
- `packages.<system>.plans-check-hook`: Self-contained `PostToolUse` hook wrapper invoking `plans hook`.
- `apps.<system>.default`: Runs `plans`.
- `flakeModules.default` / `flakeModules.devFlakeInputShadowing`: `flake-parts` module registering `checks.<system>.dev-flake-input-shadowing`, which fails `nix flake check` if `dev/flake.nix` (when present) declares bare `nixpkgs`, `flake-parts`, or `systems` inputs instead of `dev-nixpkgs`, `dev-flake-parts`, or `dev-systems`.
- `lib.checkDevFlakeInputShadowing` / `lib.mkDevFlakeInputShadowingCheck`: Static Nix helper and derivation builder for linting `dev/flake.nix` input shadowing.
- `formatter.<system>`: Formats Nix files via `treefmt-nix` (isolated in the `dev/` partition).
- `devShells.<system>.default`: Development shell with `babashka`, `git`, and `plans` (isolated in the `dev/` partition).
- `checks.<system>.plans`: Runs the Babashka CLI and hook test suite.
- `checks.<system>.dev-flake-input-shadowing`: Verifies this flake's own `dev/flake.nix` (when present).
- `checks.<system>.dev-flake-input-shadowing-tests`: Positive and negative fixture tests for the `dev/flake.nix` input-shadowing check.
- `checks.<system>.treefmt`: Verifies Nix formatting via `treefmt-nix`.
