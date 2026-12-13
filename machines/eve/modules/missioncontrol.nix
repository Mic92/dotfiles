{ config, ... }:
{
  services.flakelets.services.missioncontrol = {
    flake = "git+https://knot.thalheim.io/mic92.thalheim.io/missioncontrol";
    autoUpdate.enable = true;
    settings = {
      domain = "missioncontrol.thalheim.io";
      shoppingUrl = "${config.services.stalwart.url}/dav/cal/missioncontrol/shopping/";
      shoppingPasswordFile = "/run/bunker-creds.sock";
    };
  };

  # An account of its own: its password cannot read anybody's mail.
  services.lldap.ensureUsers.missioncontrol = {
    email = "missioncontrol@thalheim.io";
    passwordFile = "/run/credentials/lldap-ensure.service/caldav-password@missioncontrol";
    groups = [ "mail" ];
  };

  # Static user: PostgreSQL peer authentication maps it to the role.
  users.users.missioncontrol = {
    isSystemUser = true;
    group = "missioncontrol";
  };
  users.groups.missioncontrol = { };
  # The web socket is group-restricted (0660).
  users.users.nginx.extraGroups = [ "missioncontrol" ];
}
