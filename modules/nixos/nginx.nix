{
  flake.nixosModules.nginx =
    { config, lib, ... }:
    let
      inherit (lib) mkDefault mkOption types;
      cfg = config.custom.nginx;
    in
    {
      options = {
        custom.nginx.acmeHost = mkOption {
          type = types.str;
          example = "bl.beastade.top";
          description = ''
            Name of the `security.acme.certs` entry (a wildcard certificate) that
            every nginx virtual host uses.
          '';
        };

        # Extend the virtual host submodule: every vhost is HTTPS-only and uses the
        # shared certificate unless it overrides these (they are defaults).
        services.nginx.virtualHosts = mkOption {
          type = types.attrsOf (
            types.submodule {
              config = {
                forceSSL = mkDefault true;
                useACMEHost = mkDefault cfg.acmeHost;
              };
            }
          );
        };
      };

      config = {
        networking.hosts."127.0.0.1" = builtins.attrNames config.services.nginx.virtualHosts;
        networking.firewall.allowedTCPPorts = [
          80
          443
        ];
        services.nginx = {
          enable = true;
          group = "acme";
          recommendedProxySettings = true;
          recommendedTlsSettings = true;
        };
      };
    };
}
