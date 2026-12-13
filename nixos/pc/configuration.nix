{
  pkgs,
  inputs,
  ...
}:

{
  imports = [
    # Include the results of the hardware scan.
    ./hardware-configuration.nix
    ../realtime.nix
    ../zfs.nix
    ../steam.nix
    ../kde.nix
    ../zerotier-hosts.nix
    # ./wireguard-client.nix
    inputs.nixos-hardware.nixosModules.common-cpu-amd
    inputs.nixos-hardware.nixosModules.common-gpu-nvidia
  ];

  # Detected by nixos-facter (facter.json, see AGENTS.md): drivers, firmware, microcode, ...
  hardware.facter.reportPath = ./facter.json;
  # Leave the graphics stack alone: facter's AMD module sets videoDrivers = [ "modesetting" ] (no
  # mkDefault), which drops the NVIDIA driver of this AMD iGPU + NVIDIA dGPU (PRIME sync) machine.
  # It stays with nixos-hardware's common-gpu-nvidia and hardware.nvidia below.
  hardware.facter.detected.graphics = {
    enable = false;
    amd.enable = false;
  };

  boot = {
    loader.systemd-boot = {
      netbootxyz.enable = true;
      memtest86.enable = true;
    };
    kernel.sysctl."vm.max_map_count" = 2147483642;
    extraModprobeConfig = ''
      options zfs zfs_arc_sys_free=${toString (3 * 1024 * 1024 * 1024)}
    '';
  };

  networking = {
    hostName = "adomo-pc-nixos"; # Define your hostname.
    hostId = "92b8e669";
    hosts."127.0.0.1" = [ "sr3.hydra.agoragames.com" ];
  };

  # systemd.tmpfiles.rules = [
  #   "w+ /sys/class/drm/card1/device/power_dpm_force_performance_level - - - - high"
  #   "w+ /sys/class/drm/card1/device/pp_power_profile_mode - - - - 1"
  # ];

  specialisation = {
    # old-kernel.configuration = {
    #   boot = {
    #     kernelPackages = pkgs.linuxPackages_6_1;
    #   };
    # };
  };

  hardware = {
    nvidia = {
      open = true;
      prime = {
        offload.enable = false;
        sync.enable = true;
        amdgpuBusId = "PCI:12:0:0";
        nvidiaBusId = "PCI:1:0:0";
      };
      modesetting.enable = true;
      powerManagement.enable = true;
      nvidiaSettings = false;
    };
  };
  # powerManagement.cpuFreqGovernor = "performance";

  programs = {
    gamescope.args = [
      "-r 144"
      "-W 1920 -H 1080"
    ];
  };

  services = {
    fwupd.enable = true;
    gnome.gnome-keyring.enable = false;
    pulseaudio = {
      enable = false;
      support32Bit = true;
      configFile = pkgs.runCommand "default.pa" { } ''
        sed 's/module-udev-detect$/module-udev-detect tsched=0/' \
          ${pkgs.pulseaudio}/etc/pulse/default.pa > $out
      '';
    };
    xserver = {
      deviceSection = ''
        Option "TearFree" "False"
        Option "VariableRefresh" "True"
        Option "AsyncFlipSecondaries" "true"
      '';
    };
  };

  users.users.adomas = {
    openssh.authorizedKeys.keyFiles = [
      ../keys/juice_ed25519.pub
      ../keys/yubikey.pub
      ../keys/t14.pub
    ];
  };

  system.stateVersion = "25.05"; # Did you read the comment?

}
