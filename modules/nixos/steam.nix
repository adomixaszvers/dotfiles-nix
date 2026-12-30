{
  flake.nixosModules.steam =
    { pkgs, lib, ... }:
    {
      programs = {
        steam = {
          enable = true;
          extraCompatPackages = lib.mkDefault [ pkgs.proton-ge-bin ];
          localNetworkGameTransfers.openFirewall = true;
          remotePlay.openFirewall = true;
          package = pkgs.steam.override {
            extraPkgs =
              pkgs:
              builtins.attrValues {
                inherit (pkgs)
                  # keep-sorted start
                  keyutils
                  libXScrnSaver
                  libXcursor
                  libXi
                  libXinerama
                  libkrb5
                  libpng
                  libvorbis
                  mangohud
                  # keep-sorted end
                  ;
              }
              ++ [ pkgs.stdenv.cc.cc.lib ];
          };
        };
      };
    };
}
