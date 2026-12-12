{ config, pkgs, ... }:
{
  # Value imported from the old sops-nix file; replace it with `clan vars set beelink <generator>/<file>`.
  clan.core.vars.generators.acme.prompts.namesilo-api-key = {
    description = "NameSilo API key used for ACME DNS challenges";
    type = "hidden";
    persist = true;
  };
  custom.importedVars = [ "acme" ];
  # The wildcard certificate below is used by every nginx virtual host.
  custom.nginx.acmeHost = "bl.beastade.top";
  security.acme = {
    acceptTerms = true;
    defaults.email = "adomixaszvers@gmail.com";
    certs = {
      "bl.beastade.top" = {
        dnsProvider = "namesilo";
        dnsResolver = "ns1.dnsowl.com:53";
        credentialFiles.NAMESILO_API_KEY_FILE =
          config.clan.core.vars.generators.acme.files.namesilo-api-key.path;
        environmentFile = pkgs.writeText "acme.env" ''
          NAMESILO_PROPAGATION_TIMEOUT=3600
          NAMESILO_POLLING_INTERVAL=120
          NAMESILO_TTL=3600
        '';
        extraDomainNames = [ "*.bl.beastade.top" ];
      };
    };
  };
}
