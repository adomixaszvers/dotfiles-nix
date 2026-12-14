{
  flake.homeModules.work-wayland =
    {
      pkgs,
      lib,
      ...
    }:
    {
      wayland.windowManager =
        let
          # IntelliJ registry keys can be set as -D<key>=<value> JVM options.
          #
          # compiler.ref.index=false: with it on (default), HDR (Maven, `mvn clean install` shares
          # target/classes with the IDE build) loses Find Usages / "implemented" gutters and flags
          # interfaces as "never used" after a Maven build, because the compiler backward-reference
          # index goes stale. Same as Help -> Find Action -> Registry -> compiler.ref.index.
          ideaOptions = pkgs.writeText "idea64.vmoptions" ''
            -Xmx3971m
            -Dawt.toolkit.name=WLToolkit
            -Dcompiler.ref.index=false
          '';
        in
        {
          hyprland.settings = {
            env = [
              {
                _args = [
                  "IDEA_VM_OPTIONS"
                  ideaOptions
                ];
              }
            ];
            monitor = [
              {
                output = "DP-6";
                mode = "2560x1440";
                position = "0x0";
                scale = "1.0";
              }
              {
                output = "DP-7";
                mode = "2560x1440";
                position = "2560x0";
                scale = "1.0";
              }
              # "eDP-1,disable"
            ];
          };
          niri.settings = {
            environment = {
              IDEA_VM_OPTIONS = ideaOptions.outPath;
            };
            input.touchpad.tap = { };
            _children = [
              {
                workspace = {
                  _args = [
                    "browser"
                  ];
                  open-on-output = "Dell Inc. DELL P2723D GRJX0V3";
                };
              }
              {
                workspace = {
                  _args = [
                    "dev"
                  ];
                  open-on-output = "Dell Inc. DELL P2723D 3MHX0V3";
                };
              }
            ];
          };
          sway.config = {
            input = {
              "6127:24729:Lenovo_Lenovo_Traditional_USB_Keyboard" = {
                xkb_layout = "lt,us";
                xkb_numlock = "enabled";
                xkb_options = "grp:caps_toggle";
              };
              "1:1:AT_Translated_Set_2_keyboard" = {
                xkb_layout = "lt,us";
                xkb_numlock = "enabled";
                xkb_options = "grp:caps_toggle";
              };
            };
            startup = [
              {
                command = "${lib.getExe pkgs.swayidle} -w timeout 300 '${pkgs.swaylock-effects}/bin/swaylock --clock --screenshots --effect-blur 7x5 --effect-vignette 0.5:0.5'";
              }
            ];
            output = {
              "Hewlett Packard HP E242 CNC614066M" = {
                pos = "0 0";
              };
              "Hewlett Packard HP E242 CNC6430827" = {
                pos = "1920 0";
              };
            };
          };
        };
    };
}
