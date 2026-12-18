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
      devFlakeInputShadowing = import ./nix/lib/dev-flake-input-shadowing.nix {
        lib = inputs.nixpkgs.lib;
      };

      mkPlansClasspath =
        pkgs:
        pkgs.lib.concatStringsSep ":" [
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
    in
    flake-parts.lib.mkFlake { inherit inputs; } {
      imports = [
        inputs.flake-parts.flakeModules.partitions
      ];

      systems = import inputs.systems;

      partitionedAttrs = {
        checks = "dev";
        devShells = "dev";
        formatter = "dev";
      };

      partitions.dev = {
        extraInputsFlake = ./dev;
        module = {
          _module.args = {
            inherit devFlakeInputShadowing mkPlansClasspath;
          };
          imports = [
            devFlakeInputShadowing.flakeModule
            ./dev/flake-module.nix
          ];
        };
      };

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
          plansClasspath = mkPlansClasspath pkgs;

          plansBin = pkgs.lib.fileset.toSource {
            root = ./bin;
            fileset = ./bin;
          };

          # Nix-wrapped Babashka `plans` CLI with pinned classpath and zero runtime downloads.
          plans = pkgs.writeShellApplication {
            name = "plans";
            runtimeInputs = [
              pkgs.babashka
              pkgs.git
            ];
            text = ''
              exec bb -cp "${plansClasspath}:${plansBin}" "${plansBin}/plans.clj" "$@"
            '';
          };

          # Self-contained post-edit hook wrapper wired to `packages.<system>.plans`.
          plans-check-hook = pkgs.writeShellApplication {
            name = "plans-check-hook";
            text = ''
              exec "${pkgs.lib.getExe plans}" hook "$@"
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
        };
    };
}
