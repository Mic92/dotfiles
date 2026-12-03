# The tinc key of every host. Its public key is registered in kartei, so
# a regenerated key has to be published there before the host can connect.
{
  fleet,
  lib,
  mkKind,
  pkgs,
  ...
}:
{
  hosts = lib.mapAttrs (_: _: {
    consumers.tincr-retiolum.ed25519_key = mkKind {
      scope = "host";
      outputs = [
        "value"
        "public-key"
      ];
      runtimeInputs = [ pkgs.tinc_pre ];
      script = ''
        tinc --batch --config . generate-ed25519-keys
        mv ed25519_key.priv "$out/value"
        mv ed25519_key.pub "$out/public-key"
      '';
    };
  }) fleet.hosts;
}
