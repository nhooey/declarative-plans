{
  inputs,
  devFlakeInputShadowing,
  mkPlansClasspath,
  ...
}:
{
  imports = [
    inputs.devshell.flakeModule
    inputs.treefmt-nix.flakeModule
    inputs.nix-dev-modules.flakeModules.default
  ];

  perSystem =
    { pkgs, self', ... }:
    let
      plansClasspath = mkPlansClasspath pkgs;
      inherit (self'.packages) plans plans-check-hook;
    in
    {
      nixDevModules = {
        analysisShell = {
          enable = true;
          name = "declarative-plans-analysis";
          languages = [ "clojure" ];
          extraPackages = [
            pkgs.babashka
          ];
        };

        treefmtPresets = {
          enable = true;
          markdown = false;
        };
      };

      treefmt = {
        settings.global.excludes = [
          ".agents/**"
          ".claude/**"
        ];
      };

      checks = {
        plans =
          pkgs.runCommand "declarative-plans-tests"
            {
              src = pkgs.lib.fileset.toSource {
                root = ./..;
                fileset = pkgs.lib.fileset.unions [
                  ../bin
                  ../tests
                ];
              };
              nativeBuildInputs = [
                pkgs.babashka
                pkgs.git
                plans
                plans-check-hook
              ];
            }
            ''
              export HOME=$TMPDIR
              export PLANS_BIN="${pkgs.lib.getExe plans}"
              export PLANS_CHECK_HOOK_BIN="${pkgs.lib.getExe plans-check-hook}"
              cd "$src/tests/unit"
              bb -cp "${plansClasspath}:../../bin:." test
              touch "$out"
            '';

        dev-flake-input-shadowing-tests = import ../tests/integration/dev-flake-input-shadowing.nix {
          inherit pkgs devFlakeInputShadowing;
          lib = pkgs.lib;
          fixturesRoot = ../tests/fixtures/dev-flake-input-shadowing;
        };

        clj-kondo =
          pkgs.runCommand "declarative-plans-clj-kondo"
            {
              src = pkgs.lib.fileset.toSource {
                root = ./..;
                fileset = pkgs.lib.fileset.unions [
                  ../bin
                  ../tests/unit
                ];
              };
              nativeBuildInputs = [ pkgs.clj-kondo ];
            }
            ''
              export HOME="$TMPDIR"
              clj-kondo --lint "$src/bin/plans.clj" "$src/tests/unit"
              touch "$out"
            '';
      };

      devshells.default = {
        name = "declarative-plans-dev";
        packages = [
          pkgs.babashka
          pkgs.git
          plans
        ];
      };
    };
}
