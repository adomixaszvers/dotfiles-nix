{ self, ... }:
{
  flake.homeModules.asus-laptop =
    { pkgs, ... }:
    {
      imports = builtins.attrValues {
        inherit (self.homeModules)
          # keep-sorted start
          awesomewm
          common
          xsession-common
          # keep-sorted end
          ;
      };
      home.packages = builtins.attrValues {
        inherit (pkgs)
          # keep-sorted start
          borgbackup
          compsize
          exercism
          gtypist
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
      gui.thermal-zone = 1;
      services = {
        polybar.config."module/disk" = {
          mount-1 = "/home";
        };
      };
      wayland.windowManager.sway = {
        config.input = {
          "1133:49948:Logitech_USB_Keyboard" = {
            xkb_layout = "lt,us";
            xkb_numlock = "enabled";
          };
        };
      };
    };
}
