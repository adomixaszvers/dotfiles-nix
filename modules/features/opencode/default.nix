{
  flake.homeModules.opencode =
    {
      pkgs,
      lib,
      inputs,
      myPkgs,
      config,
      system,
      ...
    }:
    let
      pythonPackages = pkgs.python3Packages.overrideScope (
        _final: prev: {
          fastmcp = prev.fastmcp.overrideAttrs (old: {
            disabledTests = (old.disabledTests or [ ]) ++ [
              # NixOS/nixpkgs#607352
              "test_storage_data_structure"
            ];
          });
        }
      );
      mcp-nixos = pkgs.mcp-nixos.override { python3Packages = pythonPackages; };
    in
    {
      xdg.configFile."opencode/instructions/codegraph.md".source = ./instructions/codegraph.md;
      xdg.configFile."opencode/instructions/comments.md".source = ./instructions/comments.md;
      xdg.configFile."opencode/instructions/environment.md".source = ./instructions/environment.md;
      xdg.configFile."opencode/instructions/executable-search.md".source =
        ./instructions/executable-search.md;
      xdg.configFile."opencode/plugins/opencode-cheat-sheet".source = myPkgs.opencode-cheat-sheet;
      # Not under opencode/plugins/: that directory is auto-loaded without options. These two are
      # loaded once, through `plugins` below, with their options.
      xdg.configFile."opencode/agent-env".source = ./plugins/agent-env;
      xdg.configFile."opencode/jj".source = ./plugins/jj;
      xdg.configFile."opencode/sesh".source = myPkgs.opencode-sesh;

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
        inputs.llm-agents.packages.${system}.ccusage
        inputs.llm-agents.packages.${system}.codegraph
        inputs.llm-agents.packages.${system}.opencode-desktop
        myPkgs.sesh
        (pkgs.writers.writeNuBin "ccusage-sessions" ''
          # Join ccusage's OpenCode session report with session titles from the OpenCode API.
          def opencode-session-titles [] {
            mut cursor = ""
            mut sessions = []
            loop {
              let url = if ($cursor | is-empty) { "/api/session" } else { $"/api/session?cursor=($cursor)" }
              let page = (^opencode api get $url | from json)
              $sessions = ($sessions | append $page.data)
              let next = ($page.cursor.next? | default "")
              if ($next | is-empty) { break }
              $cursor = $next
            }
            $sessions | reduce -f {} {|it, acc| $acc | insert $it.id $it.title }
          }

          def ccusage-sessions [] {
            let usage = (^ccusage opencode session --json -O | from json)
            let titles = (opencode-session-titles)
            $usage.sessions
            | each {|s|
                {
                  session: ($titles | get -o $s.sessionId | default $s.sessionId),
                  models: ($s.modelsUsed | str join ", "),
                  tokens: $s.totalTokens,
                  cost: $s.totalCost,
                }
              }
            | sort-by cost tokens --reverse
          }

          ccusage-sessions
        '')
      ];
      programs.opencode = {
        enable = true;
        enableMcpIntegration = false;
        package = inputs.llm-agents.packages.${system}.opencode;
        extraPackages = [ pkgs.curl ];
        settings = {
          formatter = true;
          instructions = [
            "${config.xdg.configHome}/opencode/instructions/environment.md"
            "${config.xdg.configHome}/opencode/instructions/codegraph.md"
            "${config.xdg.configHome}/opencode/instructions/comments.md"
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
            {
              action = "shell";
              resource = "fj *";
              effect = "ask";
            }
            {
              action = "shell";
              resource = "fj whoami";
              effect = "allow";
            }
            {
              action = "shell";
              resource = "fj version";
              effect = "allow";
            }
            {
              action = "shell";
              resource = "fj auth list";
              effect = "allow";
            }
            {
              action = "shell";
              resource = "fj pr search *";
              effect = "allow";
            }
            {
              action = "shell";
              resource = "fj pr view *";
              effect = "allow";
            }
            {
              action = "shell";
              resource = "fj pr status *";
              effect = "allow";
            }
            {
              action = "shell";
              resource = "fj pr review list *";
              effect = "allow";
            }
            {
              action = "shell";
              resource = "fj issue search *";
              effect = "allow";
            }
            {
              action = "shell";
              resource = "fj issue view *";
              effect = "allow";
            }
            {
              action = "shell";
              resource = "fj repo view *";
              effect = "allow";
            }
            {
              action = "shell";
              resource = "fj repo readme *";
              effect = "allow";
            }
            {
              action = "shell";
              resource = "fj release list *";
              effect = "allow";
            }
            {
              action = "shell";
              resource = "fj release view *";
              effect = "allow";
            }
            {
              action = "shell";
              resource = "fj tag list *";
              effect = "allow";
            }
            {
              action = "shell";
              resource = "fj tag view *";
              effect = "allow";
            }
            {
              action = "shell";
              resource = "fj user view *";
              effect = "allow";
            }
            {
              action = "shell";
              resource = "fj user repos *";
              effect = "allow";
            }
            {
              action = "shell";
              resource = "fj repo delete *";
              effect = "deny";
            }
            {
              action = "shell";
              resource = "fj release delete *";
              effect = "deny";
            }
            {
              action = "shell";
              resource = "fj tag delete *";
              effect = "deny";
            }
            {
              action = "shell";
              resource = "fj user key delete *";
              effect = "deny";
            }
            {
              action = "shell";
              resource = "fj user gpg delete *";
              effect = "deny";
            }
            {
              action = "shell";
              resource = "fj actions secrets *";
              effect = "deny";
            }
            {
              action = "shell";
              resource = "fj auth logout";
              effect = "deny";
            }
          ];
          plugins = [
            {
              package = "${config.xdg.configHome}/opencode/sesh";
            }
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
            {
              package = "${config.xdg.configHome}/opencode/jj";
              options.jj = lib.getExe pkgs.jujutsu;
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
              command = [ (lib.getExe mcp-nixos) ];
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
