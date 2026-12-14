{ self, ... }:
{
  flake.homeModules.common = {
    imports = builtins.attrValues {
      inherit (self.homeModules)
        # keep-sorted start
        atuin
        cli
        gui
        wm-common
        # keep-sorted end
        ;
    };
    manual.html.enable = true;
    programs.home-manager.enable = true;
    programs.keepassxc.enable = true;
    systemd.user.startServices = "sd-switch";
  };
}
