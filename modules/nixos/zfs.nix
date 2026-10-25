{
  flake.nixosModules.zfs = {
    boot = {
      supportedFilesystems = [ "zfs" ];
      zfs = {
        forceImportRoot = false;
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
