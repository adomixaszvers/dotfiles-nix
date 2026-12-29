{
  networking.firewall.interfaces.wg0.allowedTCPPorts = [ 1080 ];
  services.dante = {
    enable = true;
    config = ''
      internal: 10.6.0.1 port = 1080
      external: eth0

      clientmethod: none
      socksmethod: username none

      client pass {
        from: 10.6.0.0/24 to: 0.0.0.0/0
        log: error # connect disconnect
      }

      #generic pass statement - bind/outgoing traffic
      socks pass {
              from: 0.0.0.0/0 to: 0.0.0.0/0
              user: pi
              socksmethod: username
              command: bind connect udpassociate
              log: error # connect disconnect iooperation
      }

      #generic pass statement for incoming connections/packets
      socks pass {
              from: 0.0.0.0/0 to: 0.0.0.0/0
              socksmethod: none
              command: bindreply udpreply
              log: error # connect disconnect iooperation
      }
    '';
  };
}
