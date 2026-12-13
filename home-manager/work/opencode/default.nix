{
  pkgs,
  lib,
  inputs,
  myPkgs,
  config,
  ...
}:
{
  home.packages = [ pkgs.claude-code ];
  xdg.configFile."opencode/instructions/executable-search.md".source =
    ./instructions/executable-search.md;
  xdg.configFile."opencode/plugins/opencode-cheat-sheet".source = myPkgs.opencode-cheat-sheet;

  sops.secrets.opencode-web = {
    sopsFile = ./secrets.env;
    format = "dotenv"; # OPENCODE_SERVER_PASSWORD=..., used as systemd EnvironmentFile
  };

  systemd.user.services.opencode-web.Unit.After = [ "sops-nix.service" ];

  programs.opencode = {
    enable = true;
    enableMcpIntegration = false;
    web = {
      enable = true;
      environmentFile = config.sops.secrets.opencode-web.path;
      extraArgs = [
        "--hostname"
        "10.6.0.6"
        "--port"
        "4096"
      ];
    };
    extraPackages = [
      pkgs.curl
      pkgs.openssh # insoft-dev-vssa:netais-availability
      pkgs.pandoc # insoft-dev-vssa:change-proposal
      (pkgs.python3.withPackages (ps: [ ps.pyyaml ])) # insoft-project-context resolve.py
    ];
    settings = {
      instructions = [
        "${config.xdg.configHome}/opencode/instructions/executable-search.md"
        "${config.home.homeDirectory}/projektai/insoft/personal-instructions/task-files.md"
      ];
      skills = [
        "~/projektai/insoft/insoft-marketplace/plugins/core/"
        "~/projektai/insoft/insoft-marketplace/plugins/dev/insoft-dev/skills/"
        "~/projektai/insoft/personal-skills/"
      ];
      mcp.servers = {
        context7 = {
          type = "remote";
          url = "https://mcp.context7.com/mcp";
        };

        # Figma remote MCP server (OAuth by default; nothing secret in config)
        figma = {
          type = "remote";
          url = "https://mcp.figma.com/mcp";
        };
        intellij = {
          type = "remote";
          url = "http://127.0.0.1:64342/stream";
          oauth = false;
        };
        mcpgw = {
          type = "remote";
          url = "https://mcpgw.x.insoft.lt/mcp";
          oauth = {
            client_id = "mcpgw-cli";
          };
        };
        nu = {
          type = "local";
          command = [
            (lib.getExe pkgs.nushell)
            "--mcp"
          ];
        };
        playwright = {
          type = "local";
          command = [
            (lib.getExe pkgs.playwright-mcp)
            "--headless"
            # normal Chrome user agent instead of HeadlessChrome; some WAFs block the latter
            "--device"
            "Desktop Chrome"
          ];
        };

        # 2. NixOS, Home Manager, and Nixpkgs package/option search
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
      intellij = ./skills/intellij;
      jujutsu = ./skills/jujutsu;
      nixpkgs = ./skills/nixpkgs;
      nushell = ./skills/nushell;
      search = ./skills/search;
    };
  };
}
