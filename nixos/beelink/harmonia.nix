{ config, pkgs, ... }: {
  services.harmonia.cache = {
    enable = true;
    # FIXME: generate a public/private key pair like this:
    # $ nix-store --generate-binary-cache-key cache.yourdomain.tld-1 /var/lib/secrets/harmonia.secret /var/lib/secrets/harmonia.pub
    # services.harmonia.signKeyPaths = [ "/var/lib/secrets/harmonia.secret" ];
    signKeyPaths = [ config.clan.core.vars.generators.harmonia.files.signing-key.path ];
    settings.priority = 30;
  };
  # Value imported from the old sops-nix file; replace it with `clan vars set beelink <generator>/<file>`.
  clan.core.vars.generators.harmonia.prompts.signing-key = {
    description = "harmonia binary cache signing key (name:base64)";
    type = "hidden";
    persist = true;
  };
  custom.importedVars = [ "harmonia" ];
  # The matching public key, derived from the secret above. It is a public var, so
  # other hosts can trust the cache without a copy-pasted key.
  clan.core.vars.generators.harmonia-public = {
    dependencies = [ "harmonia" ];
    files.public-key = {
      secret = false;
      deploy = false;
    };
    runtimeInputs = [ pkgs.nix ];
    script = ''
      nix --extra-experimental-features nix-command key convert-secret-to-public \
        < "$in/harmonia/signing-key" | tr -d '\n' > "$out/public-key"
    '';
  };

  # optional if you use allowed-users in other places
  #nix.settings.allowed-users = [ "harmonia" ];

  networking.firewall.allowedTCPPorts = [
    443
    80
  ];

  services.nginx = {
    virtualHosts."cache.bl.beastade.top" = {
      locations."/".extraConfig = ''
        proxy_pass http://127.0.0.1:5000;
        proxy_set_header Host $host;
        proxy_redirect http:// https://;
        proxy_http_version 1.1;
        proxy_set_header X-Forwarded-For $proxy_add_x_forwarded_for;
        proxy_set_header Upgrade $http_upgrade;
        proxy_set_header Connection $connection_upgrade;
      '';
    };
  };
}
