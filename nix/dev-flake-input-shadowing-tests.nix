{
  pkgs,
  lib,
  devFlakeInputShadowing,
  fixturesRoot,
}:
let
  inherit (devFlakeInputShadowing)
    checkDevFlakeInputShadowing
    mkDevFlakeInputShadowingCommand
    mkDevFlakeInputShadowingCheck
    ;

  compliantPath = fixturesRoot + "/compliant/dev/flake.nix";
  missingPath = fixturesRoot + "/missing/dev/flake.nix";
  bareNixpkgsPath = fixturesRoot + "/bare-nixpkgs/dev/flake.nix";
  bareFlakePartsPath = fixturesRoot + "/bare-flake-parts/dev/flake.nix";
  bareSystemsPath = fixturesRoot + "/bare-systems/dev/flake.nix";
  bareAllPath = fixturesRoot + "/bare-all/dev/flake.nix";

  compliantResult = checkDevFlakeInputShadowing compliantPath;
  missingResult = checkDevFlakeInputShadowing missingPath;
  bareNixpkgsResult = checkDevFlakeInputShadowing bareNixpkgsPath;
  bareFlakePartsResult = checkDevFlakeInputShadowing bareFlakePartsPath;
  bareSystemsResult = checkDevFlakeInputShadowing bareSystemsPath;
  bareAllResult = checkDevFlakeInputShadowing bareAllPath;

  assertTrue =
    name: cond: if cond then true else throw "dev-flake-input-shadowing unit test failed: ${name}";

  evalAssertions = [
    (assertTrue "compliant fixture passes" (
      compliantResult.ok && compliantResult.present && compliantResult.shadowed == [ ]
    ))
    (assertTrue "missing dev/flake.nix passes" (
      missingResult.ok && !missingResult.present && missingResult.shadowed == [ ]
    ))
    (assertTrue "bare nixpkgs fails with dev-nixpkgs diagnostic" (
      !bareNixpkgsResult.ok
      && bareNixpkgsResult.shadowed == [ "nixpkgs" ]
      && lib.hasInfix "`nixpkgs`" bareNixpkgsResult.message
      && lib.hasInfix "`dev-nixpkgs`" bareNixpkgsResult.message
    ))
    (assertTrue "bare flake-parts fails with dev-flake-parts diagnostic" (
      !bareFlakePartsResult.ok
      && bareFlakePartsResult.shadowed == [ "flake-parts" ]
      && lib.hasInfix "`flake-parts`" bareFlakePartsResult.message
      && lib.hasInfix "`dev-flake-parts`" bareFlakePartsResult.message
    ))
    (assertTrue "bare systems fails with dev-systems diagnostic" (
      !bareSystemsResult.ok
      && bareSystemsResult.shadowed == [ "systems" ]
      && lib.hasInfix "`systems`" bareSystemsResult.message
      && lib.hasInfix "`dev-systems`" bareSystemsResult.message
    ))
    (assertTrue "bare all three inputs fails naming all replacements" (
      !bareAllResult.ok
      &&
        bareAllResult.shadowed == [
          "flake-parts"
          "nixpkgs"
          "systems"
        ]
      && lib.hasInfix "`flake-parts`" bareAllResult.message
      && lib.hasInfix "`dev-flake-parts`" bareAllResult.message
      && lib.hasInfix "`nixpkgs`" bareAllResult.message
      && lib.hasInfix "`dev-nixpkgs`" bareAllResult.message
      && lib.hasInfix "`systems`" bareAllResult.message
      && lib.hasInfix "`dev-systems`" bareAllResult.message
    ))
  ];

  # Positive end-to-end check derivations that must build cleanly.
  compliantCheck = mkDevFlakeInputShadowingCheck {
    inherit pkgs;
    src = fixturesRoot + "/compliant";
    name = "dev-flake-input-shadowing-fixture-compliant";
  };

  missingCheck = mkDevFlakeInputShadowingCheck {
    inherit pkgs;
    src = fixturesRoot + "/missing";
    name = "dev-flake-input-shadowing-fixture-missing";
  };

  mkFailureScript =
    name: devFlakePath:
    pkgs.writeShellScript "run-${name}" (mkDevFlakeInputShadowingCommand devFlakePath);

  bareNixpkgsScript = mkFailureScript "bare-nixpkgs" bareNixpkgsPath;
  bareFlakePartsScript = mkFailureScript "bare-flake-parts" bareFlakePartsPath;
  bareSystemsScript = mkFailureScript "bare-systems" bareSystemsPath;
  bareAllScript = mkFailureScript "bare-all" bareAllPath;
in
assert builtins.all (x: x) evalAssertions;
pkgs.runCommand "dev-flake-input-shadowing-tests"
  {
    inherit compliantCheck missingCheck;
  }
  ''
    set -euo pipefail

    assert_fails_with() {
      local label="$1"
      local script="$2"
      shift 2

      local stderr_file="$TMPDIR/stderr-$label.txt"
      if out="$TMPDIR/out-$label" "$script" 2>"$stderr_file"; then
        echo "FAIL ($label): expected non-zero exit code, got 0" >&2
        exit 1
      fi

      for expected in "$@"; do
        if ! grep -Fq -- "$expected" "$stderr_file"; then
          echo "FAIL ($label): stderr did not contain expected text: $expected" >&2
          echo "--- stderr ---" >&2
          cat "$stderr_file" >&2
          exit 1
        fi
      done
    }

    test -f "$compliantCheck"
    test -f "$missingCheck"

    assert_fails_with "bare-nixpkgs" "${bareNixpkgsScript}" '`nixpkgs`' '`dev-nixpkgs`'
    assert_fails_with "bare-flake-parts" "${bareFlakePartsScript}" '`flake-parts`' '`dev-flake-parts`'
    assert_fails_with "bare-systems" "${bareSystemsScript}" '`systems`' '`dev-systems`'
    assert_fails_with "bare-all" "${bareAllScript}" \
      '`flake-parts`' '`dev-flake-parts`' \
      '`nixpkgs`' '`dev-nixpkgs`' \
      '`systems`' '`dev-systems`'

    echo "OK: all dev-flake-input-shadowing positive and negative tests passed" > "$out"
  ''
