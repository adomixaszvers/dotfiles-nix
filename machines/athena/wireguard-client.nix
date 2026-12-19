{
  config,
  inputs,
  ...
}:
{
  imports = [ inputs.self.nixosModules.wireguard-public ];

  # Values imported from the old sops files; replace one with
  # `clan vars set athena wireguard/<file>`.
  clan.core.vars.generators.wireguard.prompts = {
    private-key = {
      description = "WireGuard private key of this host (wg0)";
      type = "hidden";
      persist = true;
    };
    endpoint = {
      description = "hermes's public WireGuard endpoint (host:port)";
      type = "hidden";
      persist = true;
    };
  };
  custom.wireguardPsks = [ "t14" ];
  custom.importedVars = [ "wireguard" ];
  networking.wg-quick = {
    interfaces.wg0 =
      let
        publicKey = config.custom.wireguardPublicKeys.hermes;
      in
      {
        address = [ "10.6.0.11/24" ];
        privateKeyFile = config.clan.core.vars.generators.wireguard.files.private-key.path;
        postUp = ''
          wg set wg0 peer ${publicKey} endpoint $(<${config.clan.core.vars.generators.wireguard.files.endpoint.path})
        '';
        peers = [
          {
            inherit publicKey;
            presharedKeyFile = config.clan.core.vars.generators."wireguard-psk-t14".files.psk.path;
            # endpoint = "192.168.1.150:51820";
            # allowedIPs = [ "0.0.0.0/0" ];
            allowedIPs = [ "10.6.0.0/24" ];
            persistentKeepalive = 25;
          }
        ];
      };
  };
}
