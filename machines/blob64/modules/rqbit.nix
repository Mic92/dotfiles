# rqbit in a network namespace whose only way out is AirVPN.
#
# The web UI has no login, so only blob64 itself can reach it:
#   ssh -L 3030:192.168.203.2:3030 blob64.x
{
  config,
  lib,
  pkgs,
  ...
}:
let
  netns = "torrent";
  hostAddress = "192.168.203.1";
  address = "192.168.203.2";
  uplink = "enp4s0";

  # Reserved at https://airvpn.org/ports/.
  peerPort = 6523;

  # Entry IP 3 of Fuyue, Ashlesha and Adhil in Frankfurt. The namespace has no
  # DNS without the VPN.
  servers = [
    "37.46.199.84"
    "37.46.199.52"
    "37.46.199.68"
  ];
  serverSet = "{ ${lib.concatStringsSep ", " servers} }";

  # OpenVPN 2.6 does not know the ovpn module of the mainline kernel.
  openvpn = pkgs.openvpn.overrideAttrs (
    finalAttrs: _: {
      version = "2.7.10";
      src = pkgs.fetchurl {
        url = "https://swupdate.openvpn.net/community/releases/openvpn-${finalAttrs.version}.tar.gz";
        hash = "sha256-BYRhOt6Xpatnvz57mf6q9qcNUPiiYApmzDLtJFjWTWM=";
      };
    }
  );

  openvpnConfig = pkgs.writeText "airvpn.conf" ''
    client
    dev tun0
    dev-type tun
    proto tcp4-client
    ${lib.concatMapStrings (ip: "remote ${ip} 443\n") servers}
    remote-random
    connect-timeout 10
    nobind
    persist-key
    auth-nocache
    verb 3
    push-peer-info
    setenv UV_IPV6 yes
    remote-cert-tls server
    data-ciphers AES-256-GCM:AES-128-GCM
    auth SHA512

    # The resolver is set for rqbit only, see below.
    dns-updown disable

    # redirect-gateway wants to replace a default route, and there is none.
    pull-filter ignore "redirect-gateway"
    route 0.0.0.0 0.0.0.0 vpn_gateway
    route-ipv6 ::/0
  '';

  ruleset = pkgs.writeText "torrent.nft" ''
    table inet filter {
      chain input {
        type filter hook input priority filter; policy drop;
        iifname "lo" accept
        ct state established,related accept
        iifname "tun0" meta l4proto { tcp, udp } th dport ${toString peerPort} accept
        iifname "tun0" meta l4proto { icmp, icmpv6 } accept
        iifname "uplink" ip saddr ${hostAddress} tcp dport ${toString config.services.rqbit.httpPort} accept
      }
      chain forward {
        type filter hook forward priority filter; policy drop;
      }
      chain output {
        type filter hook output priority filter; policy drop;
        oifname { "lo", "tun0" } accept
        oifname "uplink" meta skuid 0 ip daddr ${serverSet} tcp dport 443 accept
        oifname "uplink" ip daddr ${hostAddress} tcp sport ${toString config.services.rqbit.httpPort} ct state established accept
      }
    }
  '';
in
{
  boot.kernelModules = [ "ovpn" ];

  systemd.services.torrent-netns = {
    description = "Network namespace for rqbit";
    after = [ "network-pre.target" ];
    path = [
      pkgs.iproute2
      pkgs.nftables
    ];
    serviceConfig = {
      Type = "oneshot";
      RemainAfterExit = true;
      ExecStopPost = "-${pkgs.iproute2}/bin/ip netns del ${netns}";
    };
    script = ''
      ip netns add ${netns}
      ip netns exec ${netns} nft -f ${ruleset}
      ip link add ve-torrent type veth peer name uplink netns ${netns}
      ip addr add ${hostAddress}/30 dev ve-torrent
      ip link set ve-torrent up
      ip -n ${netns} link set lo up
      ip -n ${netns} addr add ${address}/30 dev uplink
      ip -n ${netns} link set uplink up
      ${lib.concatMapStrings (ip: "ip -n ${netns} route add ${ip} via ${hostAddress}\n") servers}
    '';
  };

  # networkd must not touch the host end of the veth pair.
  systemd.network.networks."05-ve-torrent" = {
    matchConfig.Name = "ve-torrent";
    linkConfig.Unmanaged = true;
  };

  networking.nftables.tables.torrent = {
    family = "inet";
    content = ''
      chain forward {
        type filter hook forward priority filter; policy accept;
        iifname "ve-torrent" oifname "${uplink}" ip daddr ${serverSet} tcp dport 443 accept
        iifname "ve-torrent" drop
        oifname "ve-torrent" ct state established accept
        oifname "ve-torrent" drop
      }
      chain postrouting {
        type nat hook postrouting priority srcnat; policy accept;
        iifname "ve-torrent" oifname "${uplink}" masquerade
      }
    '';
  };

  systemd.services.openvpn-airvpn = {
    description = "AirVPN for rqbit";
    wantedBy = [ "multi-user.target" ];
    bindsTo = [ "torrent-netns.service" ];
    after = [
      "torrent-netns.service"
      "network-online.target"
    ];
    wants = [ "network-online.target" ];
    serviceConfig = {
      Type = "notify";
      NetworkNamespacePath = "/run/netns/${netns}";
      ExecStart = "${lib.getExe openvpn} --suppress-timestamps --config ${openvpnConfig} --config %d/keys";
      Restart = "always";
      RestartSec = 10;
      # No /dev/net/tun, so OpenVPN cannot fall back to userspace.
      DevicePolicy = "closed";
      CapabilityBoundingSet = [ "CAP_NET_ADMIN" ];
      NoNewPrivileges = true;
      PrivateTmp = true;
      ProtectHome = true;
      ProtectSystem = "strict";
    };
  };

  services.rqbit = {
    enable = true;
    inherit peerPort;
    httpHost = "0.0.0.0";
    downloadDir = "/zdata/torrents";
  };

  # zfs create -o quota=2T zdata/torrents
  systemd.tmpfiles.rules = [ "d /zdata/torrents 0750 rqbit rqbit -" ];

  systemd.services.rqbit = {
    bindsTo = [ "torrent-netns.service" ];
    wants = [ "openvpn-airvpn.service" ];
    requires = [ "zfs-mount.service" ];
    after = [
      "torrent-netns.service"
      "openvpn-airvpn.service"
      "zfs-mount.service"
    ];
    environment.RQBIT_UPNP_PORT_FORWARD_DISABLE = "true";
    serviceConfig = {
      NetworkNamespacePath = "/run/netns/${netns}";
      # Unix sockets cross network namespaces and would leak DNS to the host.
      InaccessiblePaths = [
        "-/run/nscd"
        "-/run/dbus"
        "-/run/systemd/resolve/io.systemd.Resolve"
      ];
      BindReadOnlyPaths = [
        "${pkgs.writeText "resolv.conf" "nameserver 10.128.0.1\n"}:/etc/resolv.conf"
        "${pkgs.writeText "nsswitch.conf" "hosts: files dns\n"}:/etc/nsswitch.conf"
      ];
      Restart = "on-failure";
    };
  };
}
