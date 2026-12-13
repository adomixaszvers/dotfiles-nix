# Filesystems and swap: nixos-facter does not detect them. The rest of the hardware comes from facter.json.
_:

{

  boot.kernelModules = [ "kvm-intel" ];

  fileSystems."/" = {
    device = "/dev/disk/by-uuid/6a95c9ea-37ea-4f23-aba4-704a7577170e";
    fsType = "btrfs";
    options = [ "subvol=root/nixos/current" ];
  };

  fileSystems."/nix" = {
    device = "/dev/disk/by-uuid/6a95c9ea-37ea-4f23-aba4-704a7577170e";
    fsType = "btrfs";
    options = [ "subvol=local/nix/current" ];
  };

  fileSystems."/home" = {
    device = "/dev/disk/by-uuid/6a95c9ea-37ea-4f23-aba4-704a7577170e";
    fsType = "btrfs";
    options = [ "subvol=home/current" ];
  };

  fileSystems."/var/lib/libvirt" = {
    device = "/dev/disk/by-uuid/6a95c9ea-37ea-4f23-aba4-704a7577170e";
    fsType = "btrfs";
    options = [ "subvol=root/libvirt/current" ];
  };

  fileSystems."/var/lib/containers/storage" = {
    device = "/dev/disk/by-uuid/6a95c9ea-37ea-4f23-aba4-704a7577170e";
    fsType = "btrfs";
    options = [ "subvol=root/containers/current" ];
  };

  fileSystems."/home/adomas/.local/share/Steam" = {
    device = "/dev/disk/by-uuid/6a95c9ea-37ea-4f23-aba4-704a7577170e";
    fsType = "btrfs";
    options = [ "subvol=adomas/steam/current" ];
  };

  fileSystems."/home/adomas/.local/share/libvirt" = {
    device = "/dev/disk/by-uuid/6a95c9ea-37ea-4f23-aba4-704a7577170e";
    fsType = "btrfs";
    options = [ "subvol=adomas/libvirt/current" ];
  };

  fileSystems."/home/adomas/.local/share/containers/storage" = {
    device = "/dev/disk/by-uuid/6a95c9ea-37ea-4f23-aba4-704a7577170e";
    fsType = "btrfs";
    options = [ "subvol=adomas/containers/current" ];
  };

  fileSystems."/tmp" = {
    device = "/dev/disk/by-uuid/6a95c9ea-37ea-4f23-aba4-704a7577170e";
    fsType = "btrfs";
    options = [ "subvol=local/tmp/current" ];
  };

  swapDevices = [
    { device = "/dev/disk/by-uuid/d94b7142-7f4c-4e12-adb1-2e38fce603a1"; }
  ];

  # Enables DHCP on each ethernet and wireless interface. In case of scripted networking
  # (the default) this is the recommended approach. When using systemd-networkd it's
  # still possible to use this option, but it's recommended to use it in conjunction
  # with explicit per-interface declarations with `networking.interfaces.<interface>.useDHCP`.
  # networking.interfaces.enp0s13f0u2u1.useDHCP = lib.mkDefault true;
  # networking.interfaces.wlp0s20f3.useDHCP = lib.mkDefault true;

}
