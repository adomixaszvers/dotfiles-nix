{
  imports = [
    ./cli
    ./cli/atuin
    ./gui
    ./wm/common.nix
  ];
  manual.html.enable = true;
  programs.home-manager.enable = true;
  programs.keepassxc.enable = true;
  systemd.user.startServices = "sd-switch";
}
