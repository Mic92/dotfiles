{
  self,
  pkgs,
  ...
}:
let
  packages = self.packages.${pkgs.stdenv.hostPlatform.system};
  # The skills run khard, kagi-search, notmuch and friends from the home-manager
  # profile, noctalia, systemctl and sh from the system.
  path = "PATH=%h/.nix-profile/bin:/etc/profiles/per-user/%u/bin:/run/current-system/sw/bin";
in
{
  # On the PATH for `voice-assistant --pair`, to pair with the household's hub.
  home.packages = [ packages.voice-assistant ];

  systemd.user.services.voice-assistant = {
    Unit = {
      Description = "Wake word voice assistant";
      After = [
        "graphical-session.target"
        "pipewire.service"
      ];
      PartOf = [ "graphical-session.target" ];
    };
    Service = {
      # The journal shows where the time between a command and its reply goes.
      # My watch and phone get in with ~/.config/voice-assistant/watch-token
      # and phone-token, see machines/turingmachine/modules/caddy.nix.
      ExecStart = "${packages.voice-assistant}/bin/voice-assistant --verbose --watch 127.0.0.1:8765";
      Environment = [ path ];
      Restart = "on-failure";
      RestartSec = 5;
      Nice = 5;
    };
    Install.WantedBy = [ "graphical-session.target" ];
  };
}
