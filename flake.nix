{
  description = "Standalone CLI and check hook for declarative Markdown plan graphs, packaged as a zero-skill leaf Nix flake";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    systems.url = "github:nix-systems/default";
    flake-parts = {
      url = "github:hercules-ci/flake-parts";
      inputs.nixpkgs-lib.follows = "nixpkgs";
    };
  };

  outputs =
    inputs@{ flake-parts, ... }:
    let
      devFlakeInputShadowing = import ./nix/dev-flake-input-shadowing.nix {
        lib = inputs.nixpkgs.lib;
      };
    in
    flake-parts.lib.mkFlake { inherit inputs; } {
      imports = [ devFlakeInputShadowing.flakeModule ];

      systems = import inputs.systems;

      flake = {
        lib = {
          inherit (devFlakeInputShadowing)
            devFlakeShadowedInputs
            checkDevFlakeInputShadowing
            mkDevFlakeInputShadowingCommand
            mkDevFlakeInputShadowingCheck
            ;
        };

        flakeModules = {
          default = devFlakeInputShadowing.flakeModule;
          devFlakeInputShadowing = devFlakeInputShadowing.flakeModule;
        };
      };

      perSystem =
        { pkgs, ... }:
        let
          # Nix-pinned Clojure JARs for the Babashka `plans` CLI and its test suite.
          plansClasspath = pkgs.lib.concatStringsSep ":" [
            (pkgs.fetchurl {
              url = "https://repo.clojars.org/metosin/malli/0.20.4/malli-0.20.4.jar";
              hash = "sha256-iEAXd9gINr9al8uWgi/J3IsYgNiylivRevwL/IvuQ7o=";
            })
            (pkgs.fetchurl {
              url = "https://repo.clojars.org/aysylu/loom/1.0.2/loom-1.0.2.jar";
              hash = "sha256-SIXsyrt3R7ZhkS99WFr25ANHL/a7dJ0/kfTUTREMkdY=";
            })
            (pkgs.fetchurl {
              url = "https://repo.clojars.org/borkdude/dynaload/0.3.5/dynaload-0.3.5.jar";
              hash = "sha256-CIfAzbmvzs18SW6iWKMuQ6py52bz8GMuG9D1JFyowkw=";
            })
          ];

          plansScripts = pkgs.lib.fileset.toSource {
            root = ./scripts;
            fileset = ./scripts;
          };

          # Nix-wrapped Babashka `plans` CLI with pinned classpath and zero runtime downloads.
          plans = pkgs.writeShellApplication {
            name = "plans";
            runtimeInputs = [
              pkgs.babashka
              pkgs.git
            ];
            text = ''
              exec bb -cp "${plansClasspath}:${plansScripts}" "${plansScripts}/plans.clj" "$@"
            '';
          };

          # Self-contained post-edit hook wrapper wired to `packages.<system>.plans`.
          plans-check-hook = pkgs.writeShellApplication {
            name = "plans-check-hook";
            runtimeInputs = [
              pkgs.babashka
              plans
            ];
            text = ''
              export PLANS_BIN="${pkgs.lib.getExe plans}"
              exec "${plansScripts}/plans-check-hook.sh" "$@"
            '';
          };
        in
        {
          packages = {
            default = plans;
            inherit plans plans-check-hook;
          };

          apps.default = {
            type = "app";
            program = pkgs.lib.getExe plans;
            meta.description = "Validate, inspect, and graph declarative Markdown plan trees";
          };

          formatter = pkgs.nixfmt-tree;

          checks.plans =
            pkgs.runCommand "declarative-plans-tests"
              {
                src = pkgs.lib.fileset.toSource {
                  root = ./.;
                  fileset = pkgs.lib.fileset.unions [
                    ./scripts
                    ./tests
                  ];
                };
                nativeBuildInputs = [
                  pkgs.babashka
                  pkgs.bash
                  pkgs.git
                  plans
                ];
              }
              ''
                export HOME=$TMPDIR
                export PLANS_BIN="${pkgs.lib.getExe plans}"
                cd "$src/tests"
                bb -cp "${plansClasspath}:../scripts:." test
                touch "$out"
              '';

          checks.dev-flake-input-shadowing-tests = import ./nix/dev-flake-input-shadowing-tests.nix {
            inherit pkgs devFlakeInputShadowing;
            lib = pkgs.lib;
            fixturesRoot = ./tests/fixtures/dev-flake-input-shadowing;
          };
        };
    };
}
