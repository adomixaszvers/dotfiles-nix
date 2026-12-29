let
  port = 8090;
in
{
  services = {
    atuin = {
      inherit port;
      enable = true;
      database.createLocally = true;
      openRegistration = false;
      host = "127.0.0.1";
    };
    nginx.virtualHosts."atuin.bl.beastade.top".locations."/".proxyPass =
      "http://127.0.0.1:${toString port}";
  };
}
