{
  networking.useDHCP = false;
  systemd.network.networks."10-enp2s0" = {
    matchConfig.Name = "enp2s0";
    address = [ "192.168.1.150/24" ];
    gateway = [ "192.168.1.254" ];
    linkConfig.RequiredForOnline = "routable";
  };
}
