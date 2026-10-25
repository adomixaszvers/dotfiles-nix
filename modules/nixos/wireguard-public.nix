{
  flake.nixosModules.wireguard-public =
    { pkgs, ... }:
    {
      # The public key matching wireguard/private-key, derived from it so it never has
      # to be copied by hand. It is a public var: other machines read it at evaluation.
      clan.core.vars.generators.wireguard-public = {
        dependencies = [ "wireguard" ];
        files.public-key = {
          secret = false;
          deploy = false;
        };
        runtimeInputs = [ pkgs.wireguard-tools ];
        script = ''
          wg pubkey < "$in/wireguard/private-key" | tr -d '\n' > "$out/public-key"
        '';
      };
    };
}
