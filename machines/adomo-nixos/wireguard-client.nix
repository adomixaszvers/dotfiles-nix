{ config, lib, ... }:
{
  imports = [ ../../nixos/wireguard-public.nix ];

  # Value imported from the old sops file; replace it with
  # `clan vars set adomo-nixos wireguard/private-key`.
  clan.core.vars.generators.wireguard.prompts.private-key = {
    description = "WireGuard private key of this host (wg0)";
    type = "hidden";
    persist = true;
  };
  custom.wireguardPsks = [ "laptop" ];
  custom.importedVars = [ "wireguard" ];
  networking.wg-quick = {
    interfaces.wg0 = {
      address = [ "10.6.0.7/24" ];
      privateKeyFile = config.clan.core.vars.generators.wireguard.files.private-key.path;
      peers = [
        {
          publicKey = (import ../../nixos/wireguard-public-key.nix { inherit config lib; }) "beelink";
          presharedKeyFile = config.clan.core.vars.generators."wireguard-psk-laptop".files.psk.path;
          endpoint = "192.168.1.150:51820";
          allowedIPs = [ "10.6.0.0/24" ];
          persistentKeepalive = 25;
        }
      ];
    };
  };
}
