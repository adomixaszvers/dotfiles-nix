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
              ++ [
                pkgs.stdenv.cc.cc.lib
                (pkgs.writeShellScriptBin "launch-gamescope" ''
                  if [ -z "$WAYLAND_DISPLAY" ]; then
                    exec nice -n -11 -- gamescope "$@"
                  else
                    exec env LD_PRELOAD="" nice -n -11 -- gamescope "$@"
                  fi
                '')
              ];
          };
        };
        # use
        # `gamescope -f -- %command% & sleep 2 && renice -n -11 -p $(pgrep gamescope)`
        # as launch options
        gamescope = {
          enable = true;
          env = {
            XKB_LAYOUT = "us";
            XKB_DEFAULT_LAYOUT = "us";
          };
        };
      };
    };
}
