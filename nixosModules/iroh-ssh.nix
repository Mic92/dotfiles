# iroh-ssh NixOS module — persistent SSH-over-iroh server
#
# Runs iroh-ssh as a systemd service with DynamicUser.  Keys are
# generated once by the secret bunker and placed into the service's state
# directory so the endpoint ID stays stable across restarts.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  cfg = config.services.iroh-ssh;
in
{
  options.services.iroh-ssh = {
    enable = lib.mkEnableOption "iroh-ssh server";

    sshPort = lib.mkOption {
      type = lib.types.port;
      default = 22;
      description = "Local SSH port iroh-ssh forwards incoming connections to.";
    };
  };

  config = lib.mkIf cfg.enable {
    # Make the CLI available system-wide (for `iroh-ssh proxy`, `iroh-ssh info`, etc.)
    environment.systemPackages = [ pkgs.iroh-ssh ];

    # --- systemd service ---
    systemd.services.iroh-ssh = {
      description = "iroh-ssh server";
      after = [ "network-online.target" ];
      wants = [ "network-online.target" ];
      wantedBy = [ "multi-user.target" ];

      serviceConfig = {
        Type = "simple";
        DynamicUser = true;
        # See bunker/iroh-ssh.nix for the key pair.
        LoadCredential = [
          "key:/run/bunker-creds.sock"
          "key.public-key:/run/bunker-creds.sock"
        ];
        StateDirectory = "iroh-ssh";
        ExecStartPre = pkgs.writeShellScript "iroh-ssh-setup-keys" ''
          # Populate $HOME/.ssh from the credentials so iroh-ssh
          # finds its persistent identity in the usual location.
          mkdir -p "$STATE_DIRECTORY/.ssh"
          install -m 0600 "$CREDENTIALS_DIRECTORY/key" \
            "$STATE_DIRECTORY/.ssh/irohssh_ed25519"
          install -m 0644 "$CREDENTIALS_DIRECTORY/key.public-key" \
            "$STATE_DIRECTORY/.ssh/irohssh_ed25519.pub"
        '';
        ExecStart = "${pkgs.iroh-ssh}/bin/iroh-ssh server --persist --ssh-port ${toString cfg.sshPort}";
        Environment = "HOME=/var/lib/iroh-ssh";
        Restart = "on-failure";
        RestartSec = 5;

        # Hardening
        PrivateTmp = true;
        ProtectSystem = "strict";
        ProtectHome = true;
        NoNewPrivileges = true;
      };
    };
  };
}
