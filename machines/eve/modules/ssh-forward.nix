# These hosts have no public address; phones without a VPN client reach
# their sshd through eve, which forwards the connection over retiolum.
{ config, lib, ... }:
let
  ports = {
    turingmachine = 2022;
    blob64 = 2023;
    matchbox = 2024;
  };
  units = f: lib.mapAttrs' (host: port: lib.nameValuePair "ssh-forward-${host}" (f host port)) ports;
in
{
  networking.firewall.allowedTCPPorts = lib.attrValues ports;

  systemd.sockets = units (
    _host: port: {
      wantedBy = [ "sockets.target" ];
      listenStreams = [ (toString port) ];
    }
  );

  systemd.services = units (
    host: _port: {
      requires = [ "ssh-forward-${host}.socket" ];
      after = [ "ssh-forward-${host}.socket" ];
      serviceConfig = {
        ExecStart = "${config.systemd.package}/lib/systemd/systemd-socket-proxyd --exit-idle-time=5min ${host}.r:22";
        DynamicUser = true;
        PrivateTmp = true;
        ProtectSystem = "strict";
        ProtectHome = true;
      };
    }
  );
}
