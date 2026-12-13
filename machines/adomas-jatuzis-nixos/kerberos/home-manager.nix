{
  lib,
  pkgs,
  ...
}:
let
  identity = import ./identity.nix;
in
{
  # The identity (principal, keytab path, ...) for other home-manager modules of this config.
  options.custom.kerberos.identity = lib.mkOption {
    type = lib.types.attrs;
    readOnly = true;
    default = identity;
  };

  config = {
    home = {
      packages = [ pkgs.krb5 ];
      file.".k5identity".text = ''
        ${identity.principal} realm=${identity.realm}
      '';
      # credentials come from the root-owned keytab through gssproxy (see ./default.nix)
      sessionVariables = {
        GSS_MECH_CONFIG = "${pkgs.gssproxy}/etc/gss/mech.d/proxymech.conf";
        GSS_USE_PROXY = "yes";
        GSSPROXY_SOCKET = identity.socket;
      };
    };
    programs.firefox = {
      policies = {
        Authentication = {
          SPNEGO = [ ".insoft.lt" ];
          NTLM = [ ".insoft.lt" ];
        };
      };
    };
  };
}
