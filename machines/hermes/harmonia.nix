{ config, ... }: {
  services.harmonia.cache = {
    enable = true;
    # FIXME: generate a public/private key pair like this:
    # $ nix-store --generate-binary-cache-key cache.yourdomain.tld-1 /var/lib/secrets/harmonia.secret /var/lib/secrets/harmonia.pub
    # services.harmonia.signKeyPaths = [ "/var/lib/secrets/harmonia.secret" ];
    signKeyPaths = [ config.clan.core.vars.generators.harmonia.files.signing-key.path ];
    settings.priority = 30;
  };
  # Value imported from the old sops-nix file; replace it with `clan vars set hermes <generator>/<file>`.
  clan.core.vars.generators.harmonia.prompts.signing-key = {
    description = "harmonia binary cache signing key (name:base64)";
    type = "hidden";
    persist = true;
  };
  custom.importedVars = [ "harmonia" ];

  # optional if you use allowed-users in other places
  #nix.settings.allowed-users = [ "harmonia" ];

  networking.firewall.allowedTCPPorts = [
    443
    80
  ];

  services.nginx = {
    virtualHosts."cache.bl.beastade.top" = {
      locations."/" = {
        proxyPass = "http://127.0.0.1:5000";
        extraConfig = ''
          proxy_redirect http:// https://;
          proxy_http_version 1.1;
        '';
      };
    };
  };
}
