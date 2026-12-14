{ self, ... }:
{
  flake.homeModules.pc =
    { pkgs, ... }:
    {
      imports = builtins.attrValues {
        inherit (self.homeModules)
          # keep-sorted start
          common
          opencode
          # ./gui/lutris
          # keep-sorted end
          ;
      };
      home.packages = builtins.attrValues {
        inherit (pkgs)
          # keep-sorted start
          # gamescope
          libreoffice-stable
          mpv
          playerctl
          protonup-qt
          remmina
          # keep-sorted end
          ;
      };

      programs = {
        emacs.package = pkgs.emacs-pgtk;
        obs-studio = {
          enable = true;
          package = pkgs.obs-studio.override { cudaSupport = true; };
        };
      };

      stylix.targets.gtk.enable = false;
      qt.enable = false;
      gui.thermal-zone = 2;
      services = {
        udiskie.enable = false;
      };
      xsession.initExtra = # bash
        ''
          xset s off -dpms
          xrandr --output eDP --set TearFree on
        '';
      wayland.windowManager.hyprland.settings.monitor = [
        {
          output = "DP-3";
          mode = "1920x1080@144";
          position = "0x0";
          scale = 1;
        }
        {
          output = "DP-2";
          mode = "1920x1080@60";
          position = "1920x0";
          scale = 1;
        }
      ];
    };
}
