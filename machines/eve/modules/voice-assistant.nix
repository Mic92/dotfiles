# The voice assistant's brain for the household's devices: missioncontrol
# passes on what is typed into its assistant page. The laptop has ears and a
# brain of its own (home-manager/modules/voice-assistant.nix).
{
  config,
  pkgs,
  self,
  ...
}:
let
  brain = self.packages.${pkgs.stdenv.hostPlatform.system}.voice-assistant-brain;
  runtime = "/run/voice-assistant";
in
{
  systemd.services.voice-assistant-brain = {
    description = "Voice assistant brain";
    wantedBy = [ "multi-user.target" ];
    # What is on the PATH is what the brain finds it can do here. Lists,
    # mail and the calendar get on it once the household is to reach them.
    environment = {
      # The brain puts its sockets and its history where a session has them.
      XDG_RUNTIME_DIR = runtime;
      XDG_STATE_HOME = "/var/lib/voice-assistant";
      XDG_CONFIG_HOME = "/var/lib/voice-assistant/config";
      HOME = "/var/lib/voice-assistant";
      # Skills ask `date`; the server's own clock is UTC.
      TZ = config.services.flakelets.services.missioncontrol.settings.timezone or "Europe/Berlin";
    };
    serviceConfig = {
      # Ready once the sockets listen.
      Type = "notify";
      NotifyAccess = "all";
      # The eval socket would let everyone in the group run code as the brain.
      ExecStart = "${brain}/bin/va-brain --no-eval";
      User = "voice-assistant";
      Group = "voice-assistant";
      RuntimeDirectory = "voice-assistant";
      RuntimeDirectoryMode = "0750";
      StateDirectory = "voice-assistant";
      # Sockets the group may connect to.
      UMask = "0007";
      Restart = "on-failure";
      RestartSec = 2;

      NoNewPrivileges = true;
      ProtectSystem = "strict";
      ProtectHome = true;
      PrivateTmp = true;
      PrivateDevices = true;
      ProtectKernelModules = true;
      ProtectKernelTunables = true;
      ProtectKernelLogs = true;
      ProtectControlGroups = true;
      ProtectClock = true;
      RestrictRealtime = true;
      RestrictSUIDSGID = true;
      RestrictNamespaces = true;
      LockPersonality = true;
      CapabilityBoundingSet = "";
      RestrictAddressFamilies = [
        "AF_UNIX"
        "AF_INET"
        "AF_INET6"
      ];
      SystemCallArchitectures = "native";
    };
  };

  users.users.voice-assistant = {
    isSystemUser = true;
    group = "voice-assistant";
  };
  users.groups.voice-assistant = { };

  # Being paired with the dashboard is what lets a device talk to the brain.
  users.users.missioncontrol.extraGroups = [ "voice-assistant" ];
  services.flakelets.services.missioncontrol.settings.assistantSocket =
    "${runtime}/voice-assistant/http.sock";
}
