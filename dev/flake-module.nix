{
  inputs,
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
            pkgs.cmark-gfm
          ];
        };

        devFlakeInputShadowing.enable = true;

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
                pkgs.cmark-gfm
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
          pkgs.cmark-gfm
          pkgs.git
          plans
        ];
      };
    };
}
