{ self, ... }:
{
  flake.homeModules.work =
    {
      pkgs,
      lib,
      myPkgs,
      config,
      inputs,
      system,
      ...
    }:
    {
      imports =
        builtins.attrValues {
          inherit (self.homeModules)
            # keep-sorted start
            common
            keepassxc-polkit
            niri
            opencode-work
            work-identity
            work-packages
            work-tools
            work-wayland
            xinitrc
            xmonad
            xrdp
            # keep-sorted end
            ;
        }
        ++ [
          # ./_legacy.nix
          inputs.self.modules.homeManager.kerberos
        ];
      gui = {
        hasBattery = true;
        thermal-zone = 1;
      };
      xdg = {
        dataFile."dbus-1/services/org.freedesktop.secrets.service".text = ''
          [D-BUS Service]
          Name=org.freedesktop.secrets
          Exec=${lib.getExe pkgs.keepassxc}
        '';

        configFile."mimeapps.list".force = true;
        mimeApps = {
          enable = true;
          defaultApplications = {
            "x-scheme-handler/https" = [
              "firefox.desktop"
              "google-chrome.desktop"
            ];
            "x-scheme-handler/http" = [
              "firefox.desktop"
              "google-chrome.desktop"
            ];
            "text/html" = [
              "firefox.desktop"
              "google-chrome.desktop"
            ];
            "inode/directory" = "org.gnome.Nautilus.desktop";
          };
        };

      };
      home = {
        sessionPath = [ config.home.sessionVariables.PNPM_HOME ];
        sessionVariables = {
          PNPM_HOME = "${config.xdg.dataHome}/pnpm";
          # see https://github.com/skywind3000/z.lua?tab=readme-ov-file#options
          TESTCONTAINERS_RYUK_DISABLED = "true";
          _ZL_EXCLUDE_DIRS = "/kiti"; # don't trigger automount with z-lua
        };
        sessionVariables.KITTY_CONF_FONT = "font_size 9";
      };
      programs = {
        gh = {
          enable = true;
          gitCredentialHelper.enable = true;
        };
        # see https://learn.microsoft.com/en-us/troubleshoot/microsoftteams/teams-sign-in/sign-in-loop
        firefox.policies.EnableTrackingProtection.Exceptions = [
          "https://teams.cloud.microsoft/"
          "https://outlook.office.com"
        ];
        jujutsu.settings = {
          aliases.jr = [
            "util"
            "exec"
            "--"
            (lib.getExe myPkgs.jj-jr)
          ];
          merge-tools.idea = {
            program = "intellij-idea";
            diff-args = [
              "diff"
              "$left"
              "$right"
            ];
            edit-args = [
              "diff"
              "$left"
              "$right"
            ];
            merge-args = [
              "merge"
              "$left"
              "$right"
              "$base"
              "$output"
            ];
          };
        };

        hyprlock = {
          enable = true;
          settings = {
            animations.enabled = false;
            general = {
              ignore_empty_input = true;
            };
            auth.fingerprint.enabled = true;
            label = [
              {
                monitor = "";
                position = "0, 100";
                text = "$TIME";
                font_size = 40;
                color = "rgb(${config.lib.stylix.colors.base05})";
                halign = "center";
                valign = "center";
              }
              {
                monitor = "";
                text = "$FPRINTPROMPT";
                text_align = "center";
                color = "rgb(${config.lib.stylix.colors.base05})";
                font_size = 24;
                position = "0, -100";
                halign = "center";
                valign = "center";
              }
            ];
          };
        };
        noctalia.settings = {
          lockscreen.enabled = true;
          idle = {
            behavior = {
              lock = {
                action = "lock";
                enabled = true;
                timeout = 300;
              };
              screen-off = {
                action = "screen_off";
                enabled = true;
                timeout = 330;
              };
            };
          };
        };
      };
      services = {
        gnome-keyring.enable = lib.mkForce false;
        shikane = {
          settings.profile = [
            {
              name = "work-duo";
              output = [
                {
                  adaptive_sync = true;
                  enable = true;
                  mode = "2560x1440@59.951Hz";
                  position = "0,0";
                  scale = 1;
                  search = [
                    "m=DELL P2723D"
                    "s=3MHX0V3"
                    "v=Dell Inc."
                  ];
                  transform = "normal";
                }
                {
                  adaptive_sync = true;
                  enable = true;
                  mode = "2560x1440@59.951Hz";
                  position = "2560,0";
                  scale = 1;
                  search = [
                    "m=DELL P2723D"
                    "s=GRJX0V3"
                    "v=Dell Inc."
                  ];
                  transform = "normal";
                }
                {
                  enable = false;
                  search = [
                    "m=0x157F"
                    "s="
                    "v=Sharp Corporation"
                  ];
                }
              ];
            }
            {
              name = "undocked";
              output = [
                {
                  adaptive_sync = false;
                  enable = true;
                  position = "0,0";
                  mode = "1920x1200@120.003Hz";
                  scale = 1;
                  search = [
                    "m=0x157F"
                    "s="
                    "v=Sharp Corporation"
                  ];
                  transform = "normal";
                }
              ];
            }
          ];
        };
        network-manager-applet.enable = true;
        polybar.config = {
          "module/temperature".thermal-zone = config.gui.thermal-zone;
          "bar/top" = {
            modules-right = "battery disk memory cpu temperature volume keyboard date time tray";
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

        shikane.enable = true;
        picom.enable = false;
        hypridle = {
          enable = false;
          settings =
            let
              isHypr = config.wayland.windowManager.hyprland.enable;
              isNiri = config.wayland.windowManager.niri.enable;
              niri = lib.getExe config.wayland.windowManager.niri.package;
              dpmsOnCmd =
                if isHypr then
                  "hyprctl dispatch dpms on"
                else if isNiri then
                  "${niri} msg action power-on-monitors"
                else
                  "";
              dpmsOffCmd =
                if isHypr then
                  "hyprctl dispatch dpms off"
                else if isNiri then
                  "${niri} msg action power-off-monitors"
                else
                  "";
            in
            {
              general = {
                before_sleep_cmd = "loginctl lock-session";
                after_sleep_cmd = dpmsOnCmd;
                lock_cmd = "pidof hyprlock || hyprlock";
              };
              listener = [
                {
                  timeout = 300;
                  on-timeout = "loginctl lock-session";
                }
                {
                  timeout = 330;
                  on-timeout = "${dpmsOffCmd}";
                  on-resume = dpmsOnCmd;
                }
              ];
            };
        };
      };
      xsession = {
        enable = lib.mkDefault true;
        importedVariables = [ "XDG_SESSION_TYPE" ];
        numlock.enable = true;
        windowManager.bspwm = {
          monitors = {
            "DP-1" = [
              "1"
              "2"
              "3"
              "4"
              "5"
            ];
            "DP-2" = [
              "6"
              "7"
              "8"
              "9"
              "10"
            ];
          };
        };
      };
      systemd.user.services = {
        agentsview = {
          Unit = {
            Description = "AgentsView session archive";
          };
          Service = {
            ExecStart = "${lib.getExe inputs.llm-agents.packages.${system}.agentsview} serve --port 18080";
            Environment = [
              "AGENTSVIEW_MODE=serve"
              "AGENTSVIEW_DATA_DIR=${config.xdg.dataHome}/agentsview"
              "AGENTSVIEW_AUTH_TOKEN_FILE=${config.xdg.dataHome}/agentsview/token"
              "AGENTSVIEW_HOST=127.0.0.1"
              "AGENTSVIEW_REQUIRE_AUTH=true"
              "AGENTSVIEW_NO_BROWSER=true"
            ];
            Restart = "on-failure";
          };
          Install.WantedBy = [ "default.target" ];
        };
        agentsview-mcp = {
          Unit = {
            Description = "AgentsView MCP server";
            After = [ "agentsview.service" ];
          };
          Service = {
            ExecStart = "${
              lib.getExe inputs.llm-agents.packages.${system}.agentsview
            } mcp --http 127.0.0.1:18085 --server http://127.0.0.1:18080 --server-token-file ${config.xdg.dataHome}/agentsview/token";
            Environment = [ "AGENTSVIEW_DATA_DIR=${config.xdg.dataHome}/agentsview" ];
            Restart = "on-failure";
          };
          Install.WantedBy = [ "default.target" ];
        };
        noctalia.Unit.ConditionEnvironment = "WAYLAND_DISPLAY";
        polkit-gnome.Unit.ConditionEnvironment = "WAYLAND_DISPLAY";
      }
      // lib.genAttrs [ "dunst" "numlockx" "setxkbmap" "xplugd" ] (_: {
        Unit.ConditionEnvironment = "XDG_SESSION_TYPE=x11";
      });

    };
}
