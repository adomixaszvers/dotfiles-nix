{ config, lib, ... }:
let
  inherit (lib) mkOption types;
  generators = config.clan.core.vars.generators;
  directory = config.clan.core.settings.directory;
  # Where clan stores the encrypted value of a secret file in this repository.
  secretFile = file: directory + "/vars/${file.rel_dir}/${file.name}/secret";
in
{
  options.custom.importedVars = mkOption {
    type = types.listOf types.str;
    default = [ ];
    example = [ "nixbot" ];
    description = ''
      Names of clan vars generators whose values are imported from the old
      sops-nix files with `clan vars set` instead of being generated.

      Evaluation fails until every file of these generators exists in the
      repository, because activating a configuration that points at a missing
      secret would break the service (or lock you out, for passwords).
    '';
  };

  config.assertions = map (name: {
    assertion = lib.all (file: builtins.pathExists (secretFile file)) (
      lib.attrValues generators.${name}.files
    );
    message = ''
      clan vars generator '${name}' has no imported value yet.
      Run scripts/import-beelink-secrets.sh on a machine that can decrypt the
      old sops files, then commit the resulting vars/ files.
    '';
  }) config.custom.importedVars;
}
