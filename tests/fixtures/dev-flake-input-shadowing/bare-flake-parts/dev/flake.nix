{
  description = "Invalid dev partition fixture declaring bare flake-parts";

  inputs = {
    dev-nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    flake-parts.url = "github:hercules-ci/flake-parts";
    dev-systems.url = "github:nix-systems/default";
  };

  outputs = _: { };
}
