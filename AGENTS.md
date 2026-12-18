# Working on this repository

This repository holds `declarative-plans`, a standalone Babashka CLI (`plans`) and post-edit hook (`plans-check-hook`) for declarative Markdown plan graphs.

## Layout

- **`bin/plans.clj`:** shipped Babashka CLI executable wrapped by `packages.<system>.plans`.
- **`dev/`:** `flake-parts` `dev` partition isolating contributor inputs (`devshell`, `nix-dev-modules`, `treefmt-nix`), checks, formatting, and dev shells from root `flake.lock`.
- **`tests/unit/`:** Babashka unit tests (`bb.edn`, `*_test.clj`, `test_runner.clj`).
- **`tests/fixtures/`:** standalone golden plan fixture trees used by the unit tests.
- **`.agents/skills.yaml`:** project skill manifest reconciled against the `agent-skills-nixpkgs` catalog.

## Checks

There is no hosted CI.

- `nix fmt`: formats Nix files via `treefmt-nix`.
- `nix flake check`: runs `checks.<system>.plans`, `checks.<system>.clj-kondo`, `checks.<system>.dev-flake-input-shadowing`, and `checks.<system>.treefmt`.

## Hygiene

- Keep public files, commits, and pull requests free of private repository names and local home-directory paths.
- Write one sentence per line in Markdown files.
- Stage new files before running Nix checks, because Nix evaluates only tracked files.
