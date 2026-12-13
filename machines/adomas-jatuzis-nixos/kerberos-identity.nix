# Single source of truth for the work Kerberos identity.
# Plain attrset (not a module) so both NixOS and home-manager configs can import it.
let
  user = "adomas.jatuzis";
  realm = "X.INSOFT.LT";
  uid = 1000;
in
{
  inherit user realm uid;
  principal = "${user}@${realm}";
  socket = "/var/lib/gssproxy/default.sock";
  # root-owned, provisioned manually with `insoft-keytab-update`; never in the repo
  keytab = "/var/lib/gssproxy/clients/${toString uid}.keytab";
}
