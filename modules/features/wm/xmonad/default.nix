{ self, ... }:
let
  extraPackages =
    hs:
    builtins.attrValues {
      inherit (hs)
        # keep-sorted start
        hostname
        xmonad
        xmonad-contrib
        xmonad-dbus
        # keep-sorted end
        ;
    };
in
{
  perSystem = { pkgs, ... }: {
    devShells.xmonad = pkgs.mkShellNoCC {
      name = "xmonad-shell";
      packages = [
        (pkgs.haskellPackages.ghcWithHoogle (
          hs: (extraPackages hs) ++ [ (hs.callPackage ./_my-colors.nix { }) ]
        ))
        pkgs.haskellPackages.haskell-language-server
      ];
    };
  };
  flake.homeModules.xmonad =
    {
      config,
      pkgs,
      lib,
      ...
    }:
    let
      inherit (pkgs) haskellPackages;
      inherit (haskellPackages) xmonad-dbus;
      launch-polybar = pkgs.writeShellScriptBin "launch-polybar" ''
        PATH=$PATH:${
          lib.makeBinPath [
            pkgs.coreutils
            pkgs.gnugrep
            pkgs.xrandr
          ]
        }

        SCREEN_ID="$1"
        MONITOR="$(xrandr --listactivemonitors | grep "''${SCREEN_ID}:" | cut -d' ' -f6)"
        if [ "$SCREEN_ID" = 0 ]; then
          BAR=top
        else
          BAR=top-extra
        fi
        SCREEN_ID="$SCREEN_ID" MONITOR="$MONITOR" polybar "$BAR"
      '';
    in
    {
      imports = builtins.attrValues {
        inherit (self.homeModules)
          # keep-sorted start
          dunst
          polybar
          # keep-sorted end
          ;
      };
      home.packages = [
        # keep-sorted start
        pkgs.pamixer
        pkgs.xdotool
        pkgs.zenity
        # keep-sorted end
      ]
      ++ [
        xmonad-dbus
        launch-polybar
      ];
      services.polybar.enable = true;
      systemd.user.services.polybar = lib.mkForce { };
      services.polybar.config = {
        "bar/top".modules-left = "xmonad";
        "bar/top-extra".modules-left = "xmonad";
        "module/xmonad" = {
          type = "custom/script";
          exec = "${lib.getExe xmonad-dbus} $SCREEN_ID";
          tail = true;
        };
      };
      xsession.windowManager.xmonad = {
        inherit extraPackages;
        enable = true;
        config = ./xmonad.hs;
        inherit haskellPackages;
        libFiles = {
          "Colors.hs" =
            pkgs.writeText "Colors.hs" # haskell
              ''
                module Colors where

                white, cyan :: String
                white = "#${config.lib.stylix.colors.base00}"
                cyan = "#${config.lib.stylix.colors.cyan}"
              '';
        };
      };
    };
}
