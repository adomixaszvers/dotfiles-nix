{ inputs, ... }:
{
  flake.homeModules.sops = inputs.sops-nix.homeManagerModules.sops;
  flake.nixosModules.sops = inputs.sops-nix.nixosModules.sops;
}
