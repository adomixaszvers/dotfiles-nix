{
  networking.useDHCP = false;
  systemd.network.networks."10-eth0" = {
    matchConfig.Name = "eth0";
    address = [ "192.168.1.207/24" ];
    gateway = [ "192.168.1.254" ];
    linkConfig.RequiredForOnline = "routable";
  };
}
