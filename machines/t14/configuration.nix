# Edit this configuration file to define what should be installed on
# your system.  Help is available in the configuration.nix(5) man page
# and in the NixOS manual (accessible by running ‘nixos-help’).

{
  config,
  pkgs,
  inputs,
  ...
}:
{
  imports = [
    ./filesystems.nix
    inputs.self.nixosModules.avahi
    inputs.self.nixosModules.fprintd
    inputs.self.nixosModules.libvirtd
    inputs.self.nixosModules.libreswan
    inputs.self.nixosModules.realtime
    inputs.self.nixosModules.zfs
    inputs.self.nixosModules.xdg-portal
    # inputs.self.nixosModules.thinkfan
    # ./powermanagement.nix
    inputs.self.nixosModules.steam
    ./wifi.nix
    ./wireguard-client.nix
    # inputs.self.nixosModules.kde
    inputs.self.nixosModules.zerotier-hosts
  ];

  boot = {
    tmp.cleanOnBoot = true;
    # From nixos-hardware's lenovo-thinkpad-t14: backlight and trackpoint quirks.
    kernelParams = [
      "nohibernate"
      "acpi_backlight=native"
      "psmouse.synaptics_intertouch=0"
    ];
  };
  # it fails on zfs
  systemd.generators = {
    systemd-gpt-auto-generator = "/dev/null";
  };
  console.font = "${pkgs.terminus_font}/share/consolefonts/ter-v32n.psf.gz";
  hardware = {
    trackpoint = {
      enable = true;
      emulateWheel = false;
    };
    usb-modeswitch.enable = true;
  };

  environment.systemPackages = [
    pkgs.android-tools
    pkgs.virt-manager
  ]
  ++ [
    config.boot.kernelPackages.cpupower
  ];

  networking = {
    domain = "lan";
    hostName = "adomo-t14"; # Define your hostname.
    hostId = "81046d10";
    wireless.extraConfig = ''
      p2p_disabled=1
    '';
  };

  programs = {
    localsend.enable = true;
    mosh.enable = true;
  };
  services = {
    blueman.enable = true;
    journald.settings.Journal.SystemMaxUse = "500M";
    atd.enable = true;
    tuned.enable = true;
    upower.enable = true;
    udev.extraRules = # udev
      ''
        # Lenovo Lenovo Essential Wireless Keyboard and Mouse Combo
        ACTION=="add", SUBSYSTEM=="usb", DRIVERS=="usb", ATTRS{idVendor}=="17ef", ATTRS{idProduct}=="60a9", ATTR{power/wakeup}="disabled"
      '';

  };

  users.users.adomas = {
    openssh.authorizedKeys.keyFiles = [
      ../../keys/juice_ed25519.pub
      ../../keys/yubikey.pub
    ];
    extraGroups = [
      "docker"
      "libvirtd"
      "adbusers"
    ];
  };

  services = {
    thinkfan = {
      sensors = [
        {
          type = "tpacpi";
          query = "/proc/acpi/ibm/thermal";
          indices = [ 0 ];
        }
        {
          name = "amdgpu";
          query = "/sys/class/hwmon";
          type = "hwmon";
          indices = [ 1 ];
        }
        {
          name = "nvme";
          query = "/sys/class/hwmon";
          type = "hwmon";
          indices = [ 1 ];
        }
      ];
    };
  };

  system.stateVersion = "25.05"; # Did you read the comment?

}
