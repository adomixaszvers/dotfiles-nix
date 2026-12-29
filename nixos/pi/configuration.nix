{
  pkgs,
  lib,
  inputs,
  ...
}:
{
  imports = [
    ./hardware-configuration.nix
    inputs.self.nixosModules.flakes
    inputs.self.nixosModules.nix-registry
    inputs.self.nixosModules.gc
    inputs.self.nixosModules.ssh-keys
    # inputs.self.nixosModules.pg-upgrade
    ./acme.nix
    ./atuin.nix
    ./home-manager.nix
    ./static-ip.nix
    ./syncthing.nix
    ./users.nix
    ./zsh.nix
    ./dante.nix
    # inputs.nixos-hardware.nixosModules.raspberry-pi-4
    inputs.self.nixosModules.sops
  ];

  nixpkgs = {
    hostPlatform = lib.mkDefault "aarch64-linux";
  };

  boot = {
    initrd.availableKernelModules = [
      "usbhid"
      "usb_storage"
      "vc4"
      "pcie_brcmstb" # required for the pcie bus to work
      "reset-raspberrypi" # required for vl805 firmware to load
    ];

    loader.systemd-boot.enable = true;
    tmp.useTmpfs = true;
  };
  # boot.loader.raspberryPi = {
  #   enable = true;
  #   version = 4;
  #   firmwareConfig = ''
  #     dtoverlay=disable-wifi
  #     dtoverlay=disable-bt
  #   '';
  # };

  documentation = {
    enable = true;
    doc.enable = false;
    info.enable = false;
  };

  programs.mosh.enable = true;

  # File systems configuration for using the installer's partition layout
  fileSystems = {
    # Prior to 19.09, the boot partition was hosted on the smaller first partition
    # Starting with 19.09, the /boot folder is on the main bigger partition.
    # The following is to be used only with older images.
    /*
      "/boot" = {
        device = "/dev/disk/by-label/NIXOS_BOOT";
        fsType = "vfat";
      };
    */
    "/" = {
      device = "/dev/disk/by-uuid/44444444-4444-4444-8888-888888888888";
      options = [ "noatime" ];
    };
    "/boot" = {
      device = "/dev/disk/by-uuid/BE86-6532";
      options = [
        "umask=077"
      ];
    };
    "/boot/firmware" = {
      device = "/dev/disk/by-uuid/2178-694E";
      # Alternatively, this could be removed from the configuration.
      # The filesystem is not needed at runtime, it could be treated
      # as an opaque blob instead of a discrete FAT32 filesystem.
      options = [
        "nofail"
        "noauto"
      ];
    };
  };

  time.timeZone = "Europe/Vilnius";

  nix = {
    optimise.automatic = true;
    settings = {
      substituters = lib.mkAfter [
        "https://nix-community.cachix.org"
        "https://adomixaszvers.cachix.org"
      ];
      trusted-public-keys = [
        "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
        "adomixaszvers.cachix.org-1:r3/lrlbDE7o/Vjk/muEU2iLIiCEZMbC09ZqiwAs64so="
      ];
      # Free up to 1GiB whenever there is less than 100MiB left.
      keep-outputs = true;
      min-free = 100 * 1024 * 1024;
      max-free = 1024 * 1024 * 1024;
    };
  };

  environment.systemPackages = builtins.attrValues {
    inherit (pkgs)
      # keep-sorted start
      bind
      git
      libraspberrypi
      lm_sensors
      neovim
      nixfmt
      wol
      # keep-sorted end
      ;
  };
  networking = {
    hostName = "raspberrypi-nixos";
    nftables.enable = true;
    useNetworkd = true;
  };
  services = {
    fstrim.enable = true;
    journald.settings.Journal.SystemMaxUse = "500M";
    openssh = {
      enable = true;
      settings = {
        PasswordAuthentication = false;
        KbdInteractiveAuthentication = false;
        PermitRootLogin = "prohibit-password";
      };
    };
    postgresql.package = pkgs.postgresql_18;
    udev.extraRules = # udev
      ''
        SUBSYSTEM=="vchiq",KERNEL=="vchiq",GROUP="video",MODE="0660"
      '';
  };
  virtualisation.podman.enable = true;
  virtualisation.oci-containers.backend = "podman";

  powerManagement.cpuFreqGovernor = "schedutil";

  system.stateVersion = "27.05";
}
