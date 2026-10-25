{ self, ... }:
{
  flake.homeModules.common = {
    imports = builtins.attrValues {
      inherit (self.homeModules)
        cli
        atuin
        gui
        wm-common
        ;
    };
    manual.html.enable = true;
    programs.home-manager.enable = true;
    programs.keepassxc.enable = true;
    systemd.user.startServices = "sd-switch";
  };
}
