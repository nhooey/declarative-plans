{ lib }:
let
  # Bare root-flake input names that silently shadow `inputs.*` when declared in
  # a flake-parts partition (`extraInputsFlake = ./dev`), mapped to their
  # required `dev-*` replacements.
  devFlakeShadowedInputs = {
    flake-parts = "dev-flake-parts";
    nixpkgs = "dev-nixpkgs";
    systems = "dev-systems";
  };

  forbiddenInputNames = builtins.attrNames devFlakeShadowedInputs;

  checkDevFlakeInputShadowing =
    devFlakePath:
    if !builtins.pathExists devFlakePath then
      {
        ok = true;
        present = false;
        shadowed = [ ];
        diagnostics = [ ];
        message = "";
      }
    else
      let
        flakeExpr = import devFlakePath;
        declaredInputs = flakeExpr.inputs or { };
        shadowed = builtins.filter (name: builtins.hasAttr name declaredInputs) forbiddenInputNames;
        diagnostics = map (
          name:
          let
            replacement = devFlakeShadowedInputs.${name};
          in
          "- `dev/flake.nix` declares bare input `${name}`, which silently shadows the root flake's `inputs.${name}`; rename it to `${replacement}`."
        ) shadowed;
        message =
          if shadowed == [ ] then
            ""
          else
            lib.concatStringsSep "\n" (
              [
                "Error: dev/flake.nix input shadowing detected in ${toString devFlakePath}."
                "flake-parts merges partition inputs via `inputs // config.extraInputs`, so bare root input names in `dev/flake.nix` silently shadow the root flake's `inputs.*`:"
              ]
              ++ diagnostics
            );
      in
      {
        ok = shadowed == [ ];
        present = true;
        inherit
          shadowed
          diagnostics
          message
          ;
      };

  mkDevFlakeInputShadowingCommand =
    devFlakePath:
    let
      result = checkDevFlakeInputShadowing devFlakePath;
    in
    if result.ok then
      ''
        echo "OK: no shadowed bare inputs in dev/flake.nix" > "$out"
      ''
    else
      ''
        cat >&2 <<'EOF'
        ${result.message}
        EOF
        exit 1
      '';

  mkDevFlakeInputShadowingCheck =
    {
      pkgs,
      src ? null,
      devFlakePath ? (
        if src != null then
          src + "/dev/flake.nix"
        else
          throw "mkDevFlakeInputShadowingCheck requires either `devFlakePath` or `src`"
      ),
      name ? "dev-flake-input-shadowing",
    }:
    pkgs.runCommand name { } (mkDevFlakeInputShadowingCommand devFlakePath);

  flakeModule =
    {
      self,
      config,
      ...
    }:
    let
      cfg = config.declarativePlans.devFlakeInputShadowing;
    in
    {
      options.declarativePlans.devFlakeInputShadowing = {
        enable = lib.mkOption {
          type = lib.types.bool;
          default = true;
          description = "Whether to enable `checks.<system>.dev-flake-input-shadowing`.";
        };
        devFlakePath = lib.mkOption {
          type = lib.types.path;
          default = self + "/dev/flake.nix";
          description = "Path to the `dev/flake.nix` partition file to lint when present.";
        };
      };

      config = lib.mkIf cfg.enable {
        perSystem =
          { pkgs, ... }:
          {
            checks.dev-flake-input-shadowing = mkDevFlakeInputShadowingCheck {
              inherit pkgs;
              devFlakePath = cfg.devFlakePath;
            };
          };
      };
    };
in
{
  inherit
    devFlakeShadowedInputs
    checkDevFlakeInputShadowing
    mkDevFlakeInputShadowingCommand
    mkDevFlakeInputShadowingCheck
    flakeModule
    ;
}
