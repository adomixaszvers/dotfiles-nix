{
  pkgs,
  lib,
  inputs,
  ...
}:
{
  programs.opencode = {
    enable = true;
    enableMcpIntegration = false;
    settings = {
      instructions = [
        "${./instructions/java-intellij.md}"
      ];
      skills = [
        "~/projektai/insoft/insoft-marketplace/plugins/core/"
        "~/projektai/insoft/insoft-marketplace/plugins/dev/insoft-dev/skills/"
      ];
      mcp.servers = {
        insoft-atlassian = {
          type = "remote";
          url = "https://docs.insoft.lt/mcp/";
          headers = {
            Authorization = "Bearer {env:MCP_JIRA_TOKEN}";
          };
          oauth = false;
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
          ];
        };

        # 2. NixOS, Home Manager, and Nixpkgs package/option search
        nixos = {
          type = "local";
          command = [ (lib.getExe pkgs.mcp-nixos) ];
        };
      };
    };
    skills = {
      caveman = inputs.caveman.outPath;
      jujutsu = ./skills/jujutsu;
      search = ./skills/search;
    };
  };
}
