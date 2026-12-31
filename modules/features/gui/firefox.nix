{
  flake.homeModules.firefox =
    { config, ... }:
    let
      autoTabDiscardId = "{c2c003ee-bd69-42a2-b0e9-6f34222cb046}";
    in
    {
      home.sessionVariables.BROWSER = "firefox";
      programs.firefox = {
        enable = true;
        configPath = "${config.xdg.configHome}/mozilla/firefox";
        policies = {
          DisablePocket = true;
          DisableTelemetry = true;
          ExtensionSettings."${autoTabDiscardId}" = {
            installation_mode = "normal_installed";
          };
          PasswordManagerEnabled = false;
          Preferences = {
            "browser.urlbar.suggest.remotetab" = {
              Value = false;
              Status = "user";
            };
          };
          SearchEngines = {
            Add = [
              {
                Name = "NixOS Package Search";
                Alias = "nixp";
                URLTemplate = "https://search.nixos.org/packages?query={searchTerms}";
                Method = "GET"; # "POST"
                IconURL = "https://search.nixos.org/favicon.png";
              }
              {
                Name = "NixOS Option Search";
                Alias = "nixo";
                URLTemplate = "https://search.nixos.org/options?query={searchTerms}";
                Method = "GET"; # "POST"
                IconURL = "https://search.nixos.org/favicon.png";
              }
              {
                Name = "Searx English";
                Alias = "sx";
                URLTemplate = "https://searx.bl.beastade.top/search?q={searchTerms}&language=en&&safesearch=2&";
                Method = "GET";
                IconURL = "https://searx.bl.beastade.top/favicon.ico";
              }
              {
                Name = "Searx Lithuanian";
                Alias = "slt";
                URLTemplate = "https://searx.bl.beastade.top/search?q={searchTerms}&language=lt&&safesearch=2&";
                Method = "GET";
                IconURL = "https://searx.bl.beastade.top/favicon.ico";
              }
            ];
            # Searx is not usuable nowadays
            Default = "Google";
          };
          "3rdparty".Extensions."${autoTabDiscardId}" = {
            mode = "url-based";
            "whitelist-url" = [ "re:(?<!music\\.)youtube\\.com" ];
            period = 600;
            number = 0;
            "./plugins/youtube/core.js" = true;
            faqs = false;
          };
        };
      };
    };
}
