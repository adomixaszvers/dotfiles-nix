{
  flake.nixosModules.realtime = {
    users = {
      users.adomas.extraGroups = [ "realtime" ];
      groups.realtime = { };
    };
    security.pam.loginLimits = [
      {
        domain = "@realtime";
        type = "-";
        item = "nice";
        value = -8;
      }
    ];
  };
}
