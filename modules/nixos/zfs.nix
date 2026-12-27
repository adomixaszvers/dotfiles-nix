{
  flake.nixosModules.zfs = {
    boot = {
      supportedFilesystems = [ "zfs" ];
      zfs = {
        requestEncryptionCredentials = false;
      };
    };
    services.zfs = {
      autoScrub = {
        enable = true;
        interval = "monthly";
      };
      trim.enable = true;
    };
  };
}
