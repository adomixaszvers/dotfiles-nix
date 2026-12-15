{ self, ... }:
{
  flake.homeModules.t14 =
    {
      pkgs,
      myPkgs,
      ...
    }:
    {
      imports = builtins.attrValues {
        inherit (self.homeModules)
          # keep-sorted start
          common
          keepassxc-polkit
          # ./wm/xsession-common
          # ./wm/xmonad
          # ./wm/hyprland
          niri
          opencode
          # ./gui/lutris
          # keep-sorted end
          ;
      };
      # imports = [ ./common.nix ];
      # gtk.enable = false;
      # qt.enable = false;
      # services = {
      #   network-manager-applet.enable = false;
      #   udiskie.enable = false;
      # };
      xresources.properties =
        let
          dpi = 120;
        in
        {
          "Xft.dpi" = dpi;
          "rofi.dpi" = dpi;
        };
      services = {
        polybar.config = {
          "bar/top" = {
            modules-right = "battery disk memory cpu temperature volume keyboard date tray";

          };
          "module/battery" = {
            type = "internal/battery";
            battery = "BAT0";
            adapter = "AC";
            format-charging = "<ramp-capacity> <label-charging>";
            format-discharging = "<ramp-capacity> <label-discharging>";
            label-charging = " c %percentage%%";
            label-discharging = " d %percentage%%";

            ramp-capacity-0 = "";
            ramp-capacity-1 = "";
            ramp-capacity-2 = "";
            ramp-capacity-3 = "";
            ramp-capacity-4 = "";
          };
        };
      };
      home.packages = builtins.attrValues {
        inherit (pkgs)
          # keep-sorted start
          borgbackup
          brightnessctl
          compsize
          exercism
          google-chrome
          gtypist
          libreoffice-stable
          mpv
          nautilus
          playerctl
          protonup-ng
          remmina
          steamtinkerlaunch
          tor-browser
          # keep-sorted end
          ;
        inherit (myPkgs)
          toggle-touchpad
          ;
      };
      gui = {
        thermal-zone = 0;
        hasBattery = true;
      };
      programs = {
        emacs.package = pkgs.emacs-pgtk;
        noctalia.settings.lockscreen.enabled = false;
      };
      xsession.initExtra = # bash
        ''
          xset s off -dpms
          xrandr --output eDP --set TearFree on
        '';
      wayland.windowManager = {
        hyprland.settings.monitor = [
          {
            output = "eDP-1";
            mode = "1920x1080";
            position = "0x0";
            scale = "1.25";
          }
        ];
        niri.settings = {
          input.touchpad.tap = { };
          _children = [
            { workspace._args = [ "browser" ]; }
            { workspace._args = [ "game" ]; }
          ];
        };
        sway = {
          config = {
            input = {
              "type:keyboard" = {
                xkb_layout = "lt,us";
                xkb_numlock = "enabled";
              };
            };
            output = {
              "eDP-1" = {
                mode = "1920x1080";
                pos = "0 0";
                adaptive_sync = "on";
                scale = "1.25";
              };
            };
          };
        };
      };
    };
}
