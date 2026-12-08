# The tinc key of every host. Its public key is registered in kartei, so
# a regenerated key has to be published there before the host can connect.
#
# The host files of all retiolum nodes are stored as well, so that a
# node that joins or changes its key reaches the hosts with `ship
# secrets apply` after an update of kartei, see nixosModules/retiolum.nix.
{
  config,
  fleet,
  inputs,
  lib,
  mkKind,
  pkgs,
  ...
}:
let
  hostFiles = builtins.toJSON (
    (import "${inputs.kartei}/modules/retiolum/hosts.nix" { inherit lib; }).tincHosts
  );
in
{
  groups.public.secrets.retiolum-hosts = mkKind {
    validation = builtins.hashString "sha256" hostFiles;
    script = ''
      cp ${pkgs.writeText "retiolum-hosts.json" hostFiles} "$out/value"
    '';
  };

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
    consumers.bunker-file-retiolum-hosts."retiolum-hosts@public" =
      config.groups.public.secrets.retiolum-hosts;
  }) fleet.hosts;
}
