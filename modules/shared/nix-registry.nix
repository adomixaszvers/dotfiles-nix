{ inputs, ... }:
let
  inherit (inputs) nixpkgs sops-nix;
in
{
  flake.homeModules.nix-registry =
    { config, ... }:
    {
      nix.registry = {
        mine.to = {
          type = "git";
          url = "file://${config.home.homeDirectory}/.config/nixpkgs";
        };
        nixpkgs.flake = nixpkgs;
        master.to = {
          type = "github";
          owner = "NixOS";
          repo = "nixpkgs";
        };
      };
    };
  flake.nixosModules.nix-registry = {
    nix = {
      settings.nix-path = [
        "nixpkgs=${nixpkgs}"
        "sops-nix=${sops-nix}"
      ];
      registry = {
        nixpkgs.flake = nixpkgs;
        sops-nix.flake = sops-nix;
      };
    };
  };
}
