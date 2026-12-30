{
  config,
  pkgs,
  ...
}:
{
  networking.firewall.interfaces.wg0.allowedTCPPorts = [ 1080 ];
  systemd.services.dante = {
    after = [ "wg-quick-wg0.service" ];
    serviceConfig.RestartSec = "10";
  };
  clan.core.vars.generators.dante = {
    prompts.password = {
      description = "SOCKS5 proxy password";
      type = "hidden";
    };
    files.hash = {
      secret = true;
      neededFor = "users";
    };
    runtimeInputs = [ pkgs.mkpasswd ];
    script = ''
      printf %s "$(cat "$prompts/password")" | mkpasswd -s | tr -d '\n' > "$out/hash"
    '';
  };
  users.users.socksproxy = {
    isSystemUser = true;
    group = "dante";
    shell = "${pkgs.shadow}/bin/nologin";
    hashedPasswordFile = config.clan.core.vars.generators.dante.files.hash.path;
  };
  services.dante = {
    enable = true;
    config = ''
      internal: 10.6.0.6 port = 1080
      external: enp0s13f0u2u4u1

      clientmethod: none
      socksmethod: username none

      client pass {
        from: 10.6.0.0/24 to: 0.0.0.0/0
        log: error # connect disconnect
      }
      client pass {
        from: 192.168.1.0/24 to: 0.0.0.0/0
        log: error # connect disconnect
      }

      #generic pass statement - bind/outgoing traffic
      socks pass {
              from: 0.0.0.0/0 to: 0.0.0.0/0
              command: bind connect udpassociate
              log: error # connect disconnect iooperation
              user: socksproxy
              socksmethod: username
      }

      #generic pass statement for incoming connections/packets
      socks pass {
              from: 0.0.0.0/0 to: 0.0.0.0/0
              command: bindreply udpreply
              log: error # connect disconnect iooperation
              socksmethod: none
      }
    '';
  };
}
