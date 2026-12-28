{
  flake.nixosModules.libreswan =
    { pkgs, config, ... }:
    {
      networking.networkmanager.plugins = [ pkgs.networkmanager-libreswan ];

      # Libreswan 5 defaults to `ikev1-policy=drop`, which makes loading an
      # IKEv1 connection fail outright ("global ikev1-policy=drop does not allow
      # IKEv1 connections").  NetworkManager's libreswan plugin always emits
      # `ikev2=never`, so "accept" is required.
      services.libreswan = {
        enable = true;
        configSetup = ''
          protostack=netkey
          ikev1-policy=accept
        '';
      };

      # Honour FortiGate's CISCO_SPLIT_INCLUDE if the gateway sends it.
      environment.etc."ipsec.d/99-cisco-split.conf".text = ''
        conn %default
          cisco-unity=yes
          cisco-split=yes
      '';
      systemd.services.ipsec.restartTriggers = [
        config.environment.etc."ipsec.d/99-cisco-split.conf".source
      ];

      # Fortinet VPN group password (IPsec PSK); XAuth password stays in the
      # NetworkManager secret agent (keyring), not in the repo.
      clan.core.vars.generators.work-vpn = {
        share = true;
        prompts.group-password = {
          description = "Fortinet VPN group password (IPsec PSK)";
          type = "hidden";
          persist = true;
        };
      };
      custom.importedVars = [ "work-vpn" ];

      sops.templates."work-vpn.env".content = ''
        VPN_GROUP_PASSWORD="${config.sops.placeholder."vars/shared/work-vpn/group-password"}"
      '';

      networking.networkmanager.ensureProfiles = {
        environmentFiles = [ config.sops.templates."work-vpn.env".path ];
        profiles."VPN Insoft" = {
          connection = {
            autoconnect = "false";
            id = "VPN Insoft";
            permissions = "user:adomas;";
            type = "vpn";
            uuid = "5c0b0f69-6c86-4bf3-9e4e-3e4da9ab3ae7";
          };
          ipv4 = {
            dns-search = "x.insoft.lt;";
            method = "auto";
            route1 = "192.168.33.105/32";
          };
          ipv6.method = "ignore";
          vpn = {
            service-type = "org.freedesktop.NetworkManager.libreswan";
            right = "vpn-ext.insoft.lt";
            # FortiClient sends the group name as ID_KEY_ID; @[...] produces that in libreswan.
            leftid = "@[insoft]";
            leftxauthusername = "adomas.jatuzis";
            ikev2 = "never";
            # FortiClient's phase 1 specifies DH2 (modp1024), which libreswan 5 dropped;
            # the gateway accepts DH5 (modp1536).
            ike = "aes256-sha2_256;modp1536,aes256-sha1;modp1536";
            esp = "aes256-sha2_256,aes128-sha1";
            pfs = "yes";
            "pskvalue-flags" = "0";
            "xauthpassword-flags" = "1";
          };
          "vpn-secrets" = {
            pskvalue = "$VPN_GROUP_PASSWORD";
          };
        };
      };
    };
}
