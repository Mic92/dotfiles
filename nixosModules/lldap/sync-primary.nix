# Primary side (eve) of the lldap postgres replication.
#
# lldap has no built-in replication, so eva pulls a pg_dump of the lldap
# database over ssh on a timer (see sync-replica.nix). This module provides
# a dedicated, command-restricted ssh account that can only produce that
# dump.
{
  pkgs,
  lib,
  config,
  ...
}:
let

  dumpScript = pkgs.writeShellApplication {
    name = "lldap-dump";
    runtimeInputs = [ config.services.postgresql.package ];
    text = ''
      exec pg_dump --clean --if-exists lldap
    '';
  };
in
{
  # The private key is a credential of lldap-sync on the replica. Its
  # public key is committed, because authorized_keys is built with the system.
  services.bunker-creds.pinned."lldap-sync@public" = ./sync-key.pub;

  users.groups.lldap-sync = { };
  users.users.lldap-sync = {
    isSystemUser = true;
    group = "lldap-sync";
    shell = "${pkgs.bash}/bin/bash";
    openssh.authorizedKeys.keys = [
      ''restrict,command="${dumpScript}/bin/lldap-dump" ${lib.trim (builtins.readFile ./sync-key.pub)}''
    ];
  };

  services.postgresql.ensureUsers = [ { name = "lldap-sync"; } ];

  # pg_dump needs SELECT on all tables of the lldap database.
  systemd.services.lldap-sync-grant = {
    after = [ "postgresql.service" ];
    requires = [ "postgresql.service" ];
    wantedBy = [ "multi-user.target" ];
    serviceConfig = {
      Type = "oneshot";
      User = "postgres";
      RemainAfterExit = true;
    };
    script = ''
      ${config.services.postgresql.package}/bin/psql -d lldap \
        -c 'GRANT pg_read_all_data TO "lldap-sync"'
    '';
  };
}
