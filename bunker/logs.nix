# Hosts that ship their journal to loki, see nixosModules/fluent-bit.nix.
{
  config,
  fleet,
  kinds,
  lib,
  ...
}:
{
  # The basic-auth password of promtail@thalheim.io, stored by hand.
  groups.loki.secrets.password = kinds.external { };

  hosts = lib.genAttrs (fleet.withTag "logs") (_: {
    consumers.fluent-bit."password@loki" = config.groups.loki.secrets.password;
  });
}
