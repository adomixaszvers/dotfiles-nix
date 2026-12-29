{ lib, ... }:
{
  networking = {
    nat = {
      enable = true;
      internalIPs = [ "192.168.100.0/24" ];
      externalInterface = "enp2s0";
    };
    nftables.tables."vpnc-proxy" = {
      family = "ip";
      content = ''
        chain prerouting {
          type nat hook prerouting priority dstnat;
          iifname "enp2s0" tcp dport 1090 dnat to 192.168.100.11:1080;
        }
        chain output {
          type nat hook output priority dstnat;
          ip daddr 192.168.1.150 tcp dport 1090 dnat to 192.168.100.11:1080;
        }
      '';
    };
  };
  containers.vpnc = {
    autoStart = false;
    enableTun = true;
    bindMounts.vpnc = {
      hostPath = "/root/darbas-vpnc.conf";
      isReadOnly = true;
      mountPoint = "/vpnc.conf";
    };
    privateNetwork = true;
    hostAddress = "192.168.100.10";
    localAddress = "192.168.100.11";
    ephemeral = true;
    config =
      { pkgs, ... }:
      {
        environment.etc."resolv.conf".text = ''
          search x.insoft.lt
          nameserver 192.168.30.11
          nameserver 192.168.30.12
          nameserver 192.168.30.1
          nameserver 9.9.9.9
          options edns0
        '';
        networking = {
          resolvconf.enable = false;
          hosts."88.119.198.57" = [
            "vpn.insoft.lt"
            "vpn-ext.insoft.lt"
          ];
          firewall.allowedTCPPorts = [ 1080 ];
          interfaces.eth0.ipv4.routes = [
            {
              address = "192.168.1.0";
              prefixLength = 24;
              via = "192.168.100.10";
            }
          ];
        };
        systemd.services.vpnc = {
          enable = true;
          after = [ "network-online.target" ];
          wants = [ "network-online.target" ];
          requires = [ "network.target" ];
          wantedBy = [ "multi-user.target" ];
          serviceConfig = {
            Restart = "on-failure";
            RestartSec = 30;
          };
          path = [ pkgs.procps ];
          script = "${lib.getExe' pkgs.vpnc "vpnc"} /vpnc.conf --no-detach --non-inter --local-port 0";
        };
        environment.etc."vpnc/post-connect.d/50-dante".text = ''
          /run/current-system/systemd/bin/systemctl restart dante
        '';
        systemd.services.dante = {
          wants = [ "vpnc.service" ];
          after = [ "vpnc.service" ];
          serviceConfig.RestartSec = "5s";
        };
        services.dante = {
          enable = true;
          config = ''
            internal: 0.0.0.0 port = 1080
            external: tun0

            clientmethod: none
            socksmethod: none

            client pass {
              from: 192.168.100.0/24 to: 0.0.0.0/0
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
            }

            #generic pass statement for incoming connections/packets
            socks pass {
                    from: 0.0.0.0/0 to: 0.0.0.0/0
                    command: bindreply udpreply
                    log: error # connect disconnect iooperation
            }
          '';
        };
        system.stateVersion = "25.05";
      };
  };
}
