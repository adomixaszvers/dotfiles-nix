{ self, ... }:
{
  flake.homeModules.opencode-work =
    {
      pkgs,
      lib,
      config,
      myPkgs,
      inputs,
      system,
      ...
    }:
    {
      imports = [ self.homeModules.opencode ];
      home.packages = [
        inputs.llm-agents.packages.${system}.claude-code
        myPkgs.opencode-wg
      ];
      programs.opencode = {
        extraPackages = [
          pkgs.openssh # insoft-dev-vssa:netais-availability
          pkgs.pandoc # insoft-dev-vssa:change-proposal
          (pkgs.python3.withPackages (ps: [ ps.pyyaml ])) # insoft-project-context resolve.py
        ];
        settings = {
          instructions = [
            "${config.home.homeDirectory}/projektai/insoft/personal-instructions/task-files.md"
            "${config.home.homeDirectory}/projektai/insoft/personal-instructions/language.md"
          ];
          skills = [
            "~/projektai/insoft/insoft-marketplace/plugins/core/"
            "~/projektai/insoft/insoft-marketplace/plugins/dev/insoft-dev/skills/"
            "~/projektai/insoft/personal-skills/"
          ];
          mcp.servers = {
            agentsview = {
              type = "remote";
              url = "http://127.0.0.1:18085/";
              oauth = false;
              headers.Authorization = "Bearer {file:${config.xdg.dataHome}/agentsview/token}";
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
            # headed variant: the browser window is visible on the host and can be taken over manually
            playwright-visible = {
              type = "local";
              command = [
                (lib.getExe pkgs.playwright-mcp)
                "--device"
                "Desktop Chrome"
              ];
            };
          };
        };
        skills.intellij = ./skills/intellij;
      };
    };
}
