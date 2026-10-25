{
  flake.nixosModules.aarch64 = {
    boot.binfmt.emulatedSystems = [ "aarch64-linux" ];
  };
}
