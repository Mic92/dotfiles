{ config, ... }:
{
  services.rsyncd = {
    enable = true;
    settings = {
      globalSection = {
        user = "rsyncd";
        group = "rsyncd";
        "use chroot" = false;
      };
      sections.public = {
        comment = "Public rsync share.";
        path = "/mnt/hdd/public";
        "auth users" = "backup";
        "secrets file" = config.services.bunker-creds.files.rsyncd-secrets.path;
      };
    };
  };
  services.bunker-creds.files.rsyncd-secrets = {
    credentials = [ "secrets-file@rsyncd" ];
    owner = "rsyncd";
    restartUnits = [ "rsyncd" ];
  };
  networking.firewall.allowedTCPPorts = [ 873 ];

  users.users.rsyncd = {
    isSystemUser = true;
    group = "rsyncd";
  };

  users.groups.rsyncd = { };

  systemd.services.rsyncd.serviceConfig = {
    AmbientCapabilities = "cap_net_bind_service";
  };

}
