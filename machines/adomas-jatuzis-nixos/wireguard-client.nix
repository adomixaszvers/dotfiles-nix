{
  config,
  lib,
  pkgs,
  ...
}:
{
  imports = [ ../../nixos/wireguard-public.nix ];

  environment.etc."NetworkManager/dnsmasq.d/wireguard".text = # ini
    ''
      addn-hosts=/etc/hosts
      address=/bl.beastade.top/10.6.0.1
      server=/wg/10.6.0.1
      rev-server=10.6.0.0/24,10.6.0.1
    '';
  # Values imported from the old sops files; replace one with
  # `clan vars set adomas-jatuzis-nixos wireguard/<file>`.
  clan.core.vars.generators.wireguard.prompts = {
    private-key = {
      description = "WireGuard private key of this host (wg0)";
      type = "hidden";
      persist = true;
    };
    endpoint = {
      description = "beelink's public WireGuard endpoint (host:port)";
      type = "hidden";
      persist = true;
    };
  };
  custom.wireguardPsks = [ "work" ];
  custom.importedVars = [ "wireguard" ];
  networking = {
    networkmanager.dns = "dnsmasq";
    firewall = {
      interfaces.wg0.allowedTCPPorts = [
        4096 # opencode web/API server (home-manager opencode-web.service, bound to 10.6.0.6)
      ];
      # interfaces = {
      #   # eno1 = { allowedUDPPorts = [ 51820 ]; };
      #   wg0 = { allowedTCPPorts = [ 1080 3389 5901 22000 8443 5900 3128 ]; };
      # };
    };
    # nameservers = lib.mkBefore [ "10.6.0.1" ];
    wg-quick.interfaces.wg0 =
      let
        publicKey = (import ../../nixos/wireguard-public-key.nix { inherit config lib; }) "beelink";
      in
      {
        address = [ "10.6.0.6/24" ];
        # listenPort = 51820;
        postUp = ''
          wg set wg0 peer ${publicKey} endpoint $(<${config.clan.core.vars.generators.wireguard.files.endpoint.path})
        '';
        peers = [
          {
            inherit publicKey;
            presharedKeyFile = config.clan.core.vars.generators."wireguard-psk-work".files.psk.path;
            allowedIPs = [
              "10.6.0.0/24"
              "192.168.1.0/24"
            ];
            persistentKeepalive = 25;
          }
        ];
        privateKeyFile = config.clan.core.vars.generators.wireguard.files.private-key.path;
      };
  };
  systemd.services.check-wg = {
    description = "Check if WG is still working";
    script = "${pkgs.inetutils}/bin/ping -c5 10.6.0.1 || ${pkgs.systemd}/bin/systemctl restart wg-quick-wg0";
    startAt = "Mon-Fri 01:00";
  };
}
