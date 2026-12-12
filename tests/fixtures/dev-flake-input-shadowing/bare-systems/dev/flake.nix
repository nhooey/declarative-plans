{
  description = "Invalid dev partition fixture declaring bare systems";

  inputs = {
    dev-nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    dev-flake-parts.url = "github:hercules-ci/flake-parts";
    systems.url = "github:nix-systems/default";
  };

  outputs = _: { };
}
