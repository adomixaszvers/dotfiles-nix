{ config, lib, ... }:
let
  # Peers that are not clan machines (phone, routers, Steam Deck, and the PC's
  # Windows install "windows-new", whose NixOS WireGuard client is disabled):
  # their preshared key lives only on beelink.
  externalPeers = [
    "telefonas"
    "rutosKompas"
    "pc"
    "samsung"
    "rycioKompas"
    "steamdeck"
  ];
  # Clan machines: one preshared key shared with the client (nixos/wireguard-psk.nix).
  sharedPeers = [
    "work"
    "laptop"
    "t14"
  ];
  secrets = config.clan.core.vars.generators.wireguard.files;
  publicKeyOf = import ../../nixos/wireguard-public-key.nix { inherit config lib; };
  sharedPsk = peer: config.clan.core.vars.generators."wireguard-psk-${peer}".files.psk.path;
in
{
  imports = [ ../../nixos/wireguard-public.nix ];

  # Values imported from the old sops files; replace one with
  # `clan vars set beelink <generator>/<file>`.
  clan.core.vars.generators.wireguard.prompts = {
    private-key = {
      description = "WireGuard server (wg0) private key";
      type = "hidden";
      persist = true;
    };
  }
  // lib.genAttrs (map (name: "psk-${name}") externalPeers) (name: {
    description = "WireGuard preshared key for peer ${lib.removePrefix "psk-" name}";
    type = "hidden";
    persist = true;
  });
  custom.wireguardPsks = sharedPeers;
  custom.importedVars = [ "wireguard" ];
  networking = {
    nat = {
      enable = true;
      externalInterface = "enp2s0";
      internalIPs = [ "10.6.0.0/24" ];
    };
    firewall.interfaces.enp2s0 = {
      allowedTCPPorts = [ 51820 ];
      allowedUDPPorts = [ 51820 ];
    };
    wireguard = {
      enable = true;
      interfaces.wg0 = {
        ips = [ "10.6.0.1/24" ];
        listenPort = 51820;
        privateKeyFile = secrets.private-key.path;

        # Internet routing for clients (masquerade) is handled by networking.nat above.
        # Clients must use the router/DNS server of choice as their DNS.
        peers = [
          {
            name = "adomo-telefonas";
            publicKey = "8aQnXeb3mM7JCRYp34CZ7NYPBr/LEhiWBx5icpln014=";
            presharedKeyFile = secrets.psk-telefonas.path;
            allowedIPs = [ "10.6.0.2/32" ];
          }
          {
            name = "rutos-kompas";
            publicKey = "lyniEfPL2BMwFS6lrip/smKNjpLPWe/LiyIWtGVQ/H4=";
            presharedKeyFile = secrets.psk-rutosKompas.path;
            allowedIPs = [ "10.6.0.3/32" ];
          }
          {
            name = "windows-new";
            publicKey = "eJvrBUU4+8zPRm/k/BgZTzimrZk97pKxz/GvVApBohE=";
            presharedKeyFile = secrets.psk-pc.path;
            allowedIPs = [ "10.6.0.5/32" ];
          }
          {
            name = "work";
            publicKey = publicKeyOf "adomas-jatuzis-nixos";
            presharedKeyFile = sharedPsk "work";
            allowedIPs = [ "10.6.0.6/32" ];
          }
          {
            name = "laptop";
            publicKey = publicKeyOf "adomo-nixos";
            presharedKeyFile = sharedPsk "laptop";
            allowedIPs = [ "10.6.0.7/32" ];
          }
          {
            name = "samsung";
            publicKey = "RRUoaihwS9llZeUYLQUvWc2B+ND25leP6hW+As5Hsw4=";
            presharedKeyFile = secrets.psk-samsung.path;
            allowedIPs = [ "10.6.0.10/32" ];
          }
          {
            name = "t14";
            publicKey = publicKeyOf "adomo-t14";
            presharedKeyFile = sharedPsk "t14";
            allowedIPs = [ "10.6.0.11/32" ];
          }
          {
            name = "rycio-kompas";
            publicKey = "GJFNOA0GxnOGoigrw5g5JksQhSAMRRKT6PXE2rZL7xw=";
            presharedKeyFile = secrets.psk-rycioKompas.path;
            allowedIPs = [ "10.6.0.12/32" ];
          }
          {
            name = "steamdeck";
            publicKey = "r0v6/SesQlu9ZubRzeEkKFC3pBQLH4XePaCZojA3oGY=";
            presharedKeyFile = secrets.psk-steamdeck.path;
            allowedIPs = [ "10.6.0.13/32" ];
          }
        ];
      };
    };
  };
}
