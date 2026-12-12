{
  config,
  pkgs,
  lib,
  ...
}:
let
  # Public key of beelink's harmonia cache, derived from its signing key.
  harmoniaPublicKey = lib.trim (
    builtins.readFile (
      config.clan.core.settings.directory + "/vars/per-machine/beelink/harmonia-public/public-key/value"
    )
  );
in
{
  imports = [
    ./pipewire.nix
    ./syncthing.nix
    ./yubikey.nix
  ];

  nixpkgs.config.allowUnfree = true;

  # The hashes live in each host's secrets/passwords.yaml (set sops.defaultSopsFile there).
  sops.secrets = {
    "adomas/password".neededForUsers = true;
    "root/password".neededForUsers = true;
  };
  users.users = {
    adomas.hashedPasswordFile = config.sops.secrets."adomas/password".path;
    root.hashedPasswordFile = config.sops.secrets."root/password".path;
  };

  # Root can only log in with this key (PermitRootLogin = prohibit-password);
  # used by `clan machines update`.
  users.users.root.openssh.authorizedKeys.keyFiles = [ ./keys/yubikey.pub ];

  nix = {
    settings = {
      keep-outputs = true;
      substituters = lib.mkAfter [
        "https://nix-community.cachix.org"
        "https://cache.nixos-cuda.org"
        "https://cache.bl.beastade.top"
        "https://adomixaszvers.cachix.org"
      ];
      trusted-public-keys = [
        "nix-community.cachix.org-1:mB9FSh9qf2dCimDSUo8Zy7bkq5CX+/rkCWyvRCYg3Fs="
        "cache.nixos-cuda.org:74DUi4Ye579gUqzH4ziL9IyiJBlDpMRn9MBN8oNan9M="
        "adomixaszvers.cachix.org-1:r3/lrlbDE7o/Vjk/muEU2iLIiCEZMbC09ZqiwAs64so="
        harmoniaPublicKey
      ];
      auto-optimise-store = true;
    };
  };

  documentation = {
    enable = true;
  };

  hardware.graphics = {
    enable = true;
    enable32Bit = true;
  };
  environment.systemPackages = builtins.attrValues {
    inherit (pkgs)
      # keep-sorted start
      acpi
      efibootmgr
      exfat
      git
      gparted
      lm_sensors
      neovim
      nixfmt
      ntfs3g
      pciutils
      psmisc
      shared-mime-info
      usbutils
      vim
      wget
      # keep-sorted end
      ;
  };
  environment.shells = [
    pkgs.zsh
    pkgs.nushell
  ];

  fonts = {
    fontDir.enable = true;
    enableGhostscriptFonts = true;
    enableDefaultPackages = true;
  };

  # sound.enable = true;
  # hardware.pulseaudio.enable = true;

  i18n = {
    defaultLocale = "en_US.UTF-8";
    extraLocaleSettings = {
      LANGUAGE = "en_US.UTF-8";
      LC_ADDRESS = "lt_LT.UTF-8";
      LC_COLLATE = "lt_LT.UTF-8";
      LC_CTYPE = "lt_LT.UTF-8";
      LC_IDENTIFICATION = "lt_LT.UTF-8";
      LC_MEASUREMENT = "lt_LT.UTF-8";
      LC_MESSAGES = "lt_LT.UTF-8";
      LC_MONETARY = "lt_LT.UTF-8";
      LC_NAME = "lt_LT.UTF-8";
      LC_NUMERIC = "lt_LT.UTF-8";
      LC_PAPER = "lt_LT.UTF-8";
      LC_TELEPHONE = "lt_LT.UTF-8";
      LC_TIME = "lt_LT.UTF-8";
    };
  };

  networking = {
    # enableIPv6 = lib.mkDefault false;
    # clan-core defaults to networkd; hosts managed by NetworkManager must not run both.
    useNetworkd = lib.mkIf config.networking.networkmanager.enable false;
    networkmanager = {
      enable = lib.mkDefault true;
      unmanaged = [
        "driver:wireguard"
        "interface-name:br-*"
        "interface-name:docker*"
        "interface-name:virbr*"
      ];
    };
  };
  systemd.services.NetworkManager-wait-online = {
    serviceConfig = {
      ExecStart = [
        ""
        "${pkgs.networkmanager}/bin/nm-online -q"
      ];
    };
  };

  programs = {
    dconf.enable = true;
    iotop = {
      enable = true;
      package = pkgs.iotop-c;
      enableDelayacct = true;
    };
    ssh.startAgent = false;
    seahorse.enable = true;
    zsh = {
      enable = true;
      syntaxHighlighting.enable = true;
    };
  };

  services = {
    acpid.enable = true;
    openssh = {
      enable = true;
      settings.PasswordAuthentication = false;
    };
    colord.enable = true;
    dbus.packages = [ pkgs.dconf ];
    flatpak.enable = true;
    gnome.gnome-keyring.enable = lib.mkDefault true;
    udisks2.enable = true;
  };

  services = {
    xserver = {
      enable = lib.mkDefault true;
      exportConfiguration = true;
      xkb.layout = "lt,us";
      desktopManager.xterm.enable = true;
      displayManager.startx.enable = lib.mkDefault true;
    };
    libinput = {
      enable = lib.mkDefault true;
      mouse.middleEmulation = lib.mkDefault false;
    };
  };

  time.timeZone = "Europe/Vilnius";

  users = {
    defaultUserShell = pkgs.zsh;
    mutableUsers = lib.mkDefault false;
    extraUsers.adomas = {
      isNormalUser = true;
      uid = 1000;
      extraGroups = [
        "networkmanager"
        "video"
        "wheel"
      ];
    };
  };
}
