# Modules every clan machine (workstations and beelink) uses; added to all of them
# by the `base` importer instance in default.nix.
{ inputs, sharedPkgs, ... }:
{
  imports = [
    inputs.self.nixosModules.flakes
    inputs.self.nixosModules.gc
    inputs.self.nixosModules.imported-vars
    inputs.self.nixosModules.nftables
    inputs.self.nixosModules.nix-registry
    inputs.self.nixosModules.wireguard-psk
    inputs.self.nixosModules.wireguard-public-key
    inputs.sops-nix.nixosModules.sops
  ];

  # One nixpkgs instance for all machines; its config (unfree allowlist, ...) is in ../config.nix.
  nixpkgs.pkgs = sharedPkgs;

  boot.loader = {
    systemd-boot.enable = true;
    efi.canTouchEfiVariables = true;
  };
}
