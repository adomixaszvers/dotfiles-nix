{ inputs, ... }:
{
  flake.homeModules.nix-registry =
    { config, ... }:
    {
      nix.registry = {
        mine.to = {
          type = "git";
          url = "file://${config.home.homeDirectory}/.config/nixpkgs";
        };
        nixpkgs.flake = inputs.nixpkgs;
        master.to = {
          type = "github";
          owner = "NixOS";
          repo = "nixpkgs";
        };
      };
    };
}
