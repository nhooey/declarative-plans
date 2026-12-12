{
  description = "Invalid dev partition fixture declaring bare nixpkgs";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    dev-flake-parts.url = "github:hercules-ci/flake-parts";
    dev-systems.url = "github:nix-systems/default";
  };

  outputs = _: { };
}
