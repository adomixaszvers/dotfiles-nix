{ self, ... }:
{
  perSystem = { pkgs, ... }: {
    devShells.qtile = pkgs.mkShellNoCC {
      name = "qtile-shell";
      packages = [
        (pkgs.python3.withPackages (
          ps:
          builtins.attrValues {
            inherit (ps)
              # keep-sorted start
              python-lsp-black
              python-lsp-server
              qtile
              # keep-sorted end
              ;
          }
        ))
      ];
    };
  };
  flake.homeModules.qtile =
    {
      pkgs,
      myPkgs,
      lib,
      ...
    }:

    {
      imports = [ self.homeModules.dunst ];
      home.packages = [
        # keep-sorted start
        myPkgs.rofi-powermenu
        pkgs.qtile
        pkgs.wofi
        # keep-sorted end
      ];
      # services.pasystray.enable = true;
      services.kanshi.enable = true;
      xsession.windowManager.command = "qtile start";
      home.sessionVariables = {
        XKB_DEFAULT_LAYOUT = "lt,us";
      };
      xdg.configFile."qtile/config.py" = {
        source = ./config.py;
        onChange = "qtile cmd-obj -o cmd -f reload_config 2>/dev/null || true";
      };
      xdg.configFile."qtile/autostart.sh".source = pkgs.writers.writeDash "autostart.sh" ''
        if [ -n "$WAYLAND_DISPLAY" ]; then
          ${lib.getExe pkgs.kanshi} &
        fi
      '';
    };
}
