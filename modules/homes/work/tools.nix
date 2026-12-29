{
  flake.homeModules.work-tools =
    {
      pkgs,
      lib,
      config,
      ...
    }:
    let
      inherit (config.custom.kerberos) identity;
    in
    {
      home.packages = builtins.attrValues {
        # keep-sorted start block=yes
        insoft-keytab-update =
          pkgs.writers.writeDashBin "insoft-keytab-update"
            {
              makeWrapperArgs = [
                "--prefix"
                "PATH"
                ":"
                "${lib.makeBinPath [
                  pkgs.coreutils
                  pkgs.heimdal
                  pkgs.util-linux
                ]}"
              ];
            }
            ''
              set -eu
              PRINCIPAL=${identity.principal}
              KEYTAB="''${INSOFT_KEYTAB:-${identity.keytab}}"

              tmp="$(mktemp -d)"
              trap 'stty echo 2>/dev/null || true; rm -rf "$tmp"' EXIT
              chmod 700 "$tmp"

              printf 'New AD password for %s: ' "$PRINCIPAL" >&2
              stty -echo
              IFS= read -r pw
              stty echo
              printf '\n' >&2

              for enctype in aes256-cts-hmac-sha1-96 aes128-cts-hmac-sha1-96; do
                if ! printf '%s\n%s\n' "$pw" "$pw" \
                  | KEYTAB="$tmp/new.keytab" PRINCIPAL="$PRINCIPAL" ENCTYPE="$enctype" \
                    script -qec 'ktutil -k "$KEYTAB" add -p "$PRINCIPAL" -V 1 -e "$ENCTYPE"' /dev/null >/dev/null; then
                  echo "failed to add $enctype to $tmp/new.keytab" >&2
                  exit 1
                fi
              done
              unset pw

              # prove the keytab works before replacing the old one
              kinit -c "FILE:$tmp/cc" -k -t "$tmp/new.keytab" "$PRINCIPAL"

              sudo install -D -m 0600 -o root -g root "$tmp/new.keytab" "$KEYTAB"
              echo "updated $KEYTAB"
            '';
        insoft-password-expires =
          pkgs.writers.writeDashBin "insoft-password-expires"
            {
              makeWrapperArgs = [
                "--prefix"
                "PATH"
                ":"
                "${lib.makeBinPath [
                  pkgs.bc
                  pkgs.coreutils
                  pkgs.openldap
                ]}"
              ];
            }
            ''
              LDAP_SEARCH="$(ldapsearch -LLL -Y GSSAPI \
                -b 'dc=x,dc=insoft,dc=lt' \
                '(sAMAccountName=${identity.user})' \
                msDS-UserPasswordExpiryTimeComputed)"
              LDAP="$(echo "$LDAP_SEARCH"| grep msDS-UserPasswordExpiryTimeComputed| cut -d' ' -f2)"
              date -d @"$(echo "($LDAP / 10000000) - 11644473600" | bc)" '+%Y-%m-%d %H:%M'
            '';
        # keep-sorted end
      };
    };
}
