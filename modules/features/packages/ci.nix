{
  perSystem = { self', lib, ... }: {
    nixbotJobs = lib.mapAttrs' (name: lib.nameValuePair "package-${name}") self'.packages;
  };
}
