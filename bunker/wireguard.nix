# Every member has its own key pair. The public keys are published to the
# group of the unit, so every member can load them.
#
# Every two members that talk to each other also share a preshared key.
# It keeps recorded traffic safe from a quantum computer, which could
# break the Curve25519 handshake. Each is in a group of its own, so that
# no third member can read it.
{
  config,
  fleet,
  lib,
  kinds,
  ...
}:
let
  inherit (fleet.wireguard) controllers peers pskGroup;
  members = controllers // peers;
  key = kinds.wireguardKey {
    scope = "host";
    publish.public-key = "wireguard-mesh";
  };
  # Peers only talk to controllers, controllers to every member.
  neighbours =
    host: lib.attrNames (removeAttrs (if controllers ? ${host} then members else controllers) [ host ]);
  pskGroups = host: map (pskGroup host) (neighbours host);
in
{
  groups = lib.genAttrs (lib.unique (lib.concatMap pskGroups (lib.attrNames controllers))) (_: {
    secrets.psk = kinds.random { format = "base64"; };
  });

  hosts = lib.mapAttrs (host: _: {
    consumers.wireguard-mesh = {
      inherit key;
    }
    // lib.listToAttrs (
      map (group: lib.nameValuePair "psk@${group}" config.groups.${group}.secrets.psk) (pskGroups host)
    );
  }) members;
}
