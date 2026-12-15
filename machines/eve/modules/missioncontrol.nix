{ config, ... }:
{
  services.flakelets.services.missioncontrol = {
    flake = "git+https://knot.thalheim.io/mic92.thalheim.io/missioncontrol";
    autoUpdate.enable = true;
    settings = {
      domain = "missioncontrol.thalheim.io";
      # Stalwart names accounts by their mail address.
      choreListsUrl = "${config.services.stalwart.url}/dav/cal/missioncontrol%40thalheim.io/";
      shoppingUrl = "${config.services.stalwart.url}/dav/cal/missioncontrol%40thalheim.io/shopping/";
      shoppingUser = "missioncontrol@thalheim.io";
      shoppingPasswordFile = "/run/bunker-creds.sock";
      # Open Food Facts names a product in the language its entry was
      # started in; the household writes its lists in English.
      productsLanguage = "en";
      # Photos of the shopping, receipts and date prints are read by the
      # Qwen behind the local gateway (see ./litellm.nix).
      visionUrl = "http://localhost:${toString config.services.litellm.port}/v1";
      visionModel = "qwen3.8-27b";
      # The file the hermes module has written for its container.
      visionKeyFile = config.services.bunker-creds.files.litellm-master-key.path;
      # What the assistant looks up on the web and its routes.
      searchSessionFile = "/run/bunker-creds.sock";
      mapsKeyFile = "/run/bunker-creds.sock";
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
