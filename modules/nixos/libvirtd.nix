{
  flake.nixosModules.libvirtd = {
    networking.nat.enable = true;
    # libvirt's own nftables/iptables rules no longer override the NixOS firewall,
    # so let guests reach dnsmasq (DHCP + DNS) on libvirt bridges (virbr*).
    networking.firewall.interfaces."virbr*" = {
      allowedTCPPorts = [ 53 ];
      allowedUDPPorts = [
        53
        67
      ];
    };
    virtualisation.libvirtd = {
      enable = true;
      qemu = {
        runAsRoot = false;
        swtpm.enable = true;
      };
    };
  };
}
