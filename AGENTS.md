# Working on this repository

This repository holds `declarative-plans`, a standalone Babashka CLI (`plans`), post-edit hook (`plans-check-hook`), and Nix check library for declarative Markdown plan graphs.

## Layout

- **`bin/plans.clj`:** shipped Babashka CLI executable wrapped by `packages.<system>.plans`.
- **`nix/lib/dev-flake-input-shadowing.nix`:** exported Nix library and `flake-parts` module verifying that `dev/flake.nix` uses `dev-`-prefixed shared inputs.
- **`dev/`:** `flake-parts` `dev` partition isolating contributor inputs (`devshell`, `treefmt-nix`), checks, formatting, and the default dev shell from root `flake.lock`.
- **`tests/unit/`:** Babashka unit tests (`bb.edn`, `*_test.clj`, `test_runner.clj`).
- **`tests/integration/`:** Nix integration tests for `dev-flake-input-shadowing`.
- **`tests/fixtures/`:** standalone fixture trees used by the unit and integration tests.
- **`.agents/skills.yaml`:** project skill manifest reconciled against the `agent-skills-nixpkgs` catalog.

## Checks

There is no hosted CI.

- `nix fmt`: formats Nix files via `treefmt-nix`.
- `nix flake check`: runs `checks.<system>.plans`, `checks.<system>.dev-flake-input-shadowing`, `checks.<system>.dev-flake-input-shadowing-tests`, and `checks.<system>.treefmt`.

## Hygiene

- Keep public files, commits, and pull requests free of private repository names and local home-directory paths.
- Write one sentence per line in Markdown files.
- Stage new files before running Nix checks, because Nix evaluates only tracked files.
