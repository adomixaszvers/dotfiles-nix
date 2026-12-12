{ pkgs, ... }:
{
  imports = [
    ./common.nix
    ./cli/atuin
    ./cli/jujutsu.nix
    ./wm/xsession-common.nix
    ./wm/xmonad
  ];
  home.packages = builtins.attrValues {
    inherit (pkgs)
      # keep-sorted start
      borgbackup
      compsize
      exercism
      gtypist
      keepassxc
      mpv
      nautilus
      playerctl
      protonup-ng
      qbittorrent
      remmina
      tor-browser
      # keep-sorted end
      ;
  };
  home.sessionVariables = {
    BROWSER = "firefox";
  };
  gui.thermal-zone = 1;
  services = {
    polybar.config."module/disk" = {
      mount-1 = "/home";
    };
  };
  stylix.enable = true;
  wayland.windowManager.sway = {
    config.input = {
      "1133:49948:Logitech_USB_Keyboard" = {
        xkb_layout = "lt,us";
        xkb_numlock = "enabled";
      };
    };
  };
}
