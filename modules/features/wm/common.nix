{
  flake.homeModules.wm-common =
    {
      lib,
      pkgs,
      myPkgs,
      config,
      ...
    }:

    {
      qt = {
        enable = lib.mkDefault true;
        platformTheme.name = "adwaita";
      };
      services.udiskie = {
        enable = lib.mkDefault true;
        automount = false;
      };
      stylix = {
        icons.enable = lib.mkDefault true;
        targets = {
          gtk.enable = lib.mkDefault true;
        };
      };
      home.packages = [
        myPkgs.maimpick
        (myPkgs.rofi-powermenu.override { rofi = config.programs.rofi.finalPackage; })
      ];
      home.sessionVariables =
        let
          askpass = "${pkgs.seahorse}/libexec/seahorse/ssh-askpass";
        in
        {
          SSH_ASKPASS = askpass;
          SUDO_ASKPASS = askpass;
        };
    };
}
