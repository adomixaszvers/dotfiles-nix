{
  flake.homeModules.opencode =
    {
      pkgs,
      lib,
      inputs,
      myPkgs,
      config,
      ...
    }:
    {
      xdg.configFile."opencode/instructions/codegraph.md".source = ./instructions/codegraph.md;
      xdg.configFile."opencode/instructions/executable-search.md".source =
        ./instructions/executable-search.md;
      xdg.configFile."opencode/plugins/opencode-cheat-sheet".source = myPkgs.opencode-cheat-sheet;
      # Not under opencode/plugins/: that directory is auto-loaded without options. This one is
      # loaded once, through `plugins` below, with its env options.
      xdg.configFile."opencode/agent-env".source = ./plugins/agent-env;

      # Agent-only jj settings: no pager, no color, never open an editor.
      # Selected for the agent through JJ_CONFIG, not for the user's own shell.
      xdg.configFile."jj/agent.toml".source = (pkgs.formats.toml { }).generate "jj-agent.toml" {
        ui = {
          color = "never";
          diff-editor = ":builtin";
          editor = "true";
          paginate = "never";
        };
      };

      home.packages = [
        pkgs.ccusage
        pkgs.codegraph
      ];
      programs.opencode = {
        enable = true;
        enableMcpIntegration = false;
        extraPackages = [ pkgs.curl ];
        settings = {
          instructions = [
            "${config.xdg.configHome}/opencode/instructions/codegraph.md"
            "${config.xdg.configHome}/opencode/instructions/executable-search.md"
          ];
          permissions = [
            {
              action = "shell";
              resource = "codegraph init *";
              effect = "ask";
            }
            {
              action = "shell";
              resource = "codegraph init --help";
              effect = "allow";
            }
          ];
          plugins = [
            {
              package = "${config.xdg.configHome}/opencode/agent-env";
              options.env = {
                EDITOR = "true";
                GIT_EDITOR = "true";
                GIT_PAGER = "cat";
                GIT_TERMINAL_PROMPT = "0";
                JJ_CONFIG = "${config.xdg.configHome}/jj/config.toml:${config.xdg.configHome}/jj/agent.toml";
                JJ_EDITOR = "true";
                NO_COLOR = "1";
                PAGER = "cat";
              };
            }
          ];
          mcp.servers = {
            codegraph = {
              type = "local";
              command = [
                (lib.getExe pkgs.codegraph)
                "serve"
                "--mcp"
              ];
              codemode = false;
            };
            context7 = {
              type = "remote";
              url = "https://mcp.context7.com/mcp";
            };
            nu = {
              type = "local";
              command = [
                (lib.getExe pkgs.nushell)
                "--mcp"
              ];
            };
            nixos = {
              type = "local";
              command = [ (lib.getExe pkgs.mcp-nixos) ];
            };
          };
          # LLM-written commands are far more often bash than zsh
          shell = lib.getExe pkgs.bash;
        };
        skills = {
          caveman = inputs.caveman.outPath;
          jujutsu = ./skills/jujutsu;
          nixpkgs = ./skills/nixpkgs;
          nushell = ./skills/nushell;
          search = ./skills/search;
        };
      };
    };
}
