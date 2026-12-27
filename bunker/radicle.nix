# The identity of the radicle node of a host. The key pair is written to
# two files, because several units of nixosModules/radicle-node.nix use it.
{
  config,
  fleet,
  kinds,
  lib,
  ...
}:
let
  hosts = fleet.withTag "radicle";
  group = host: "radicle-${host}";
in
{
  groups = lib.listToAttrs (
    map (host: lib.nameValuePair (group host) { secrets.key = kinds.sshKey { }; }) hosts
  );

  hosts = lib.genAttrs hosts (
    host:
    let
      inherit (config.groups.${group host}.secrets) key;
    in
    {
      files = {
        radicle-key = key;
        radicle-pub = {
          secret = key;
          output = "public-key";
        };
      };
    }
  );
}
