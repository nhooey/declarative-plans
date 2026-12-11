# declarative-plans

Standalone CLI (`plans`) and post-edit hook (`plans-check-hook`) for declarative Markdown plan graphs, packaged as a zero-skill leaf Nix flake.

## Usage

```bash
plans [-C <dir>] <check|ready|status|graph> [plan] [--open] [--stale] [--json] [--format mermaid|dot] [--plans <dir>]
```

When `--plans` is omitted, `plans` resolves `Plan root:` from `<dir>/.agents/skills/software-design-declarative-plan-graph.preferences.md` (if present) before falling back to `<dir>/plans`.

## Flake outputs

- `packages.<system>.default` / `packages.<system>.plans`: Nix-wrapped Babashka `plans` CLI with pinned Clojars JARs and zero runtime downloads.
- `packages.<system>.plans-check-hook`: Self-contained `PostToolUse` hook wrapper invoking `plans`.
- `apps.<system>.default`: Runs `plans`.
- `checks.<system>.plans`: Runs the Babashka CLI and hook test suite.

## Attribution

Extracted from `nhooey/software-design-skills` (`skills/software-design-declarative-plan-graph/scripts/` and `tests/software-design-declarative-plan-graph/`) so consumers can depend on `plans` without pulling skill-ecosystem inputs.
