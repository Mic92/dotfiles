# The wireguard mesh that is described in machines/fleet.nix.
#
# The private key, the public keys of the other members and the keys
# shared with them come from the secret bunker as credentials of one
# unit, which sets up the interface.
{
  config,
  fleet,
  lib,
  pkgs,
  ...
}:
let
  inherit (fleet.wireguard)
    controllers
    peers
    domain
    pskGroup
    ;
  host = config.networking.hostName;
  interface = "wireguard";
  isController = controllers ? ${host};
  # The default of 1420 needs a full 1500 byte underlay when the endpoint
  # is reached over IPv6. PPPoE and DS-Lite uplinks are smaller, and their
  # packet-too-big errors never reach the inner connection, so it stalls.
  mtu = 1380;

  peerAddress = controller: peer: "${controllers.${controller}.prefix}:${peers.${peer}.suffix}";

  # What this host sets up for each other member.
  controllerEntry = name: controller: {
    allowedIPs = [ "${controller.prefix}::/56" ];
    endpoint =
      config.networking.wireguardMesh.endpoints.${name}
        or "${controller.endpoint}:${toString controller.port}";
  };
  # A controller routes the addresses of a peer in every controller's subnet.
  peerEntry = name: _: {
    allowedIPs = map (controller: "${peerAddress controller name}/96") (lib.attrNames controllers);
    endpoint = null;
  };
  others =
    lib.mapAttrs controllerEntry (removeAttrs controllers [ host ])
    // lib.optionalAttrs isController (lib.mapAttrs peerEntry peers);

  psk = name: "psk@${pskGroup host name}";

  setPeer = name: peer: ''
    wg set ${interface} peer "$(cat "$CREDENTIALS_DIRECTORY/${name}")" \
      preshared-key "$CREDENTIALS_DIRECTORY/${psk name}" \
      allowed-ips ${lib.concatStringsSep "," peer.allowedIPs} \
      persistent-keepalive 25 ${lib.optionalString (peer.endpoint != null) "endpoint ${peer.endpoint}"}
  '';
  # The /40 of a controller covers the subnets of all controllers.
  addresses =
    if isController then
      [ "${controllers.${host}.prefix}::1/40" ]
    else
      map (controller: "${peerAddress controller host}/56") (lib.attrNames controllers);
in
{
  options.networking.wireguardMesh.endpoints = lib.mkOption {
    type = lib.types.attrsOf lib.types.str;
    default = { };
    example = {
      eve = "127.0.0.1:51821";
    };
    description = "Where this host reaches a controller, if not at its public endpoint.";
  };

  config = lib.mkIf (isController || peers ? ${host}) {
    networking.extraHosts = lib.concatLines (
      lib.mapAttrsToList (name: controller: "${controller.prefix}::1 ${name}.${domain}") controllers
      ++ lib.mapAttrsToList (name: peer: "${peerAddress peer.controller name} ${name}.${domain}") peers
    );

    boot.kernel.sysctl = lib.mkIf isController { "net.ipv6.conf.all.forwarding" = 1; };
    networking.firewall.allowedUDPPorts = lib.mkIf isController [ controllers.${host}.port ];

    # This is not networking.wireguard, because its unit is ordered before
    # network.target. A unit that waits for the bunker there keeps the
    # network from coming up, and on eve the bunker itself from starting.
    services.bunker-creds.consumers.wireguard-mesh = [
      "key"
    ]
    ++ lib.attrNames others
    ++ map psk (lib.attrNames others);
    systemd.services.wireguard-mesh = {
      description = "Wireguard mesh";
      wantedBy = [ "multi-user.target" ];
      path = [
        pkgs.iproute2
        pkgs.wireguard-tools
      ];
      serviceConfig = {
        Type = "oneshot";
        RemainAfterExit = true;
        ExecStopPost = "-${lib.getExe' pkgs.iproute2 "ip"} link del ${interface}";
      };
      script = ''
        # An interface that something else made, such as networkd before
        # this module was used, is replaced.
        ip link del ${interface} 2> /dev/null || true
        ip link add ${interface} mtu ${toString mtu} type wireguard
        wg set ${interface} private-key "$CREDENTIALS_DIRECTORY/key" ${lib.optionalString isController "listen-port ${toString controllers.${host}.port}"}
        ${lib.concatMapStrings (address: ''
          ip addr add ${address} dev ${interface}
        '') addresses}
        ${lib.concatStrings (lib.mapAttrsToList setPeer others)}
        ip link set ${interface} up
      '';
    };
  };
}
