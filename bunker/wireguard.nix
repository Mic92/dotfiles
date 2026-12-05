# Every member has its own key pair. The public keys are published to the
# group of the unit, so every member can load them.
{
  fleet,
  lib,
  kinds,
  ...
}:
let
  members = fleet.wireguard.controllers // fleet.wireguard.peers;
  key = kinds.wireguardKey {
    scope = "host";
    publish.public-key = "wireguard-mesh";
  };
in
{
  hosts = lib.mapAttrs (_: _: { consumers.wireguard-mesh.key = key; }) members;
}
