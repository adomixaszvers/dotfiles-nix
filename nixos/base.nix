# Modules every clan machine (workstations and beelink) uses; added to all of them
# by the `base` importer instance in default.nix.
{ inputs, ... }:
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

  boot.loader = {
    systemd-boot.enable = true;
    efi.canTouchEfiVariables = true;
  };
}
