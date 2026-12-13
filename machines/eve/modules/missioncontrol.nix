{
  # Kitchen dashboard, run as a flakelet: routing and the database come from
  # its http/v1 export and postgres/v1 claim (bridges are enabled in
  # nixbot.nix).
  services.flakelets.services.missioncontrol = {
    flake = "git+https://knot.thalheim.io/mic92.thalheim.io/missioncontrol";
    autoUpdate.enable = true;
    settings.domain = "missioncontrol.thalheim.io";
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
