# Modules every clan machine (workstations and beelink) uses; added to all of them
# by the `base` importer instance in default.nix.
{ inputs, sharedPkgs, ... }:
{
  imports = [
    ./flakes.nix
    ./gc.nix
    ./imported-vars.nix
    ./nftables.nix
    ./nix-registry.nix
    ./wireguard-psk.nix
    inputs.sops-nix.nixosModules.sops
  ];

  # One nixpkgs instance for all machines; its config (unfree allowlist, ...) is in ../config.nix.
  nixpkgs.pkgs = sharedPkgs;

  boot.loader = {
    systemd-boot.enable = true;
    efi.canTouchEfiVariables = true;
  };
}
