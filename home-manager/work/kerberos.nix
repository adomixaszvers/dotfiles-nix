{ pkgs, ... }:
let
  identity = import ../../machines/adomas-jatuzis-nixos/kerberos-identity.nix;
in
{
  home = {
    packages = [ pkgs.krb5 ];
    file.".k5identity".text = ''
      ${identity.principal} realm=${identity.realm}
    '';
    # credentials come from the root-owned keytab through gssproxy (see machines/adomas-jatuzis-nixos/kerberos.nix)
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
}
