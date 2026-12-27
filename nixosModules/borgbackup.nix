{
  config,
  fleet,
  lib,
  pkgs,
  site,
  ...
}:
let
  inherit (site.borgbackup) server directory;
  host = config.networking.hostName;
  clients = fleet.withTag "backup";
  files = config.services.bunker-creds.files;

  jobModule =
    { name, ... }:
    {
      paths = config.backup.folders;
      environment = {
        BORG_RSH = "ssh -i ${files.borgbackup-ssh.path} -o StrictHostKeyChecking=accept-new -o IdentitiesOnly=Yes -o PasswordAuthentication=no";
        BORG_RELOCATED_REPO_ACCESS_IS_OK = "yes";
      };
      compression = "auto,zstd";
      startAt = "*-*-* 01:00:00";
      persistentTimer = true;
      encryption = {
        mode = "repokey";
        passCommand = "cat ${files.borgbackup-repokey.path}";
      };
      prune.keep = {
        within = "1d";
        daily = 7;
        weekly = 4;
        monthly = 0;
      };
      preHook = lib.optionalString config.networking.networkmanager.enable ''
        # wait until network is available and not metered
        while ! ${pkgs.networkmanager}/bin/nm-online --quiet || ${pkgs.networkmanager}/bin/nmcli --terse --fields GENERAL.METERED dev show 2>/dev/null | grep --quiet "yes"; do
          sleep 60
        done
      '';
      postHook = ''
        cat > /var/log/telegraf/borgbackup-job-${config.networking.hostName}${
          lib.optionalString (name != "blob64") "-${name}"
        }.service <<EOF
        task,frequency=daily last_run=$(date +%s)i,exit_status=''${exitStatus}i
        EOF
      '';
      extraArgs = lib.mkIf (name == "storagebox") "--remote-path=borg-1.4";
      exclude = [
        "*.pyc"
        "*.o"
        "*/node_modules/*"
        "/home/*/go/"
        "/home/*/.direnv"
        "/home/*/.cache"
        "/home/*/.cargo"
        "/home/*/.npm"
        "/home/*/.m2"
        "/home/*/.gradle"
        "/home/*/.opam"
        "/home/*/.clangd"
        "/home/*/.config/Ferdium/Partitions"
        "/home/*/.mozilla/firefox/*/storage"
        "/home/*/Android"
        "/var/lib/containerd"
        "/var/lib/docker/"
        "/var/log/journal"
        "/var/lib/systemd"
        "/var/cache"
        "/var/tmp"
        "/var/log"

        "/home/joerg/sync"
        "/home/joerg/Videos"
        "/home/joerg/mnt"
      ]
      # already included in database backup
      ++ lib.optional config.services.postgresqlBackup.enable "/var/lib/postgresql";
    };
  jobs = map (name: "borgbackup-job-${name}") (builtins.attrNames config.services.borgbackup.jobs);
in
{
  imports = [ ./borgbackup-zfs-snapshots.nix ];

  options.backup.folders = lib.mkOption {
    type = lib.types.listOf lib.types.str;
    default = [ ];
    description = "The folders that the borgbackup jobs of this host back up.";
  };

  options.services.borgbackup.jobs = lib.mkOption {
    type = lib.types.attrsOf (lib.types.submodule jobModule);
  };

  config = lib.mkMerge [
    (lib.mkIf (lib.elem host clients) {
      backup.folders = [
        "/home"
        "/var"
        "/root"
      ]
      ++ lib.optional config.networking.networkmanager.enable "/etc/NetworkManager";

      services.borgbackup.jobs.${server}.repo = "borg@${site.borgbackup.address}:${directory}/${host}";

      # Files instead of credentials, so that `borg-job-<name>` also works
      # in a shell.
      services.bunker-creds.files = {
        borgbackup-ssh.restartUnits = jobs;
        borgbackup-repokey.restartUnits = jobs;
      };

      systemd.services = lib.genAttrs jobs (_: {
        serviceConfig.ReadWritePaths = [ "/var/log/telegraf" ];
      });
    })

    (lib.mkIf (host == server) {
      environment.systemPackages = [ pkgs.borgbackup ];
      users.users.borg = {
        isSystemUser = true;
        useDefaultShell = true;
        group = "borg";
      };
      users.groups.borg = { };
      systemd.tmpfiles.rules = map (client: "d ${directory}/${client} 0700 borg borg -") clients;

      # The keys of the clients come from the bunker, so the list of
      # authorized keys is written at runtime. srvos forces the global
      # list of files, hence the Match block.
      services.openssh.extraConfig = ''
        Match User borg
          AuthorizedKeysFile /run/bunker-files/authorized_keys/%u
      '';
      services.bunker-creds.files.borgbackup-authorized-keys = {
        path = "/run/bunker-files/authorized_keys/borg";
        mode = "0444";
        credentials = clients;
        content = lib.concatMapStrings (client: ''
          printf 'command="cd %s && borg serve --restrict-to-repository .",restrict %s\n' \
            ${lib.escapeShellArg "${directory}/${client}"} "$(cat "$CREDENTIALS_DIRECTORY/${client}")"
        '') clients;
      };
    })
  ];
}
