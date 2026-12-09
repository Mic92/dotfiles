# sshd with a host certificate, so that clients only have to know the CA.
{ config, fleet, ... }:
let
  certificate = config.services.bunker-creds.files.ssh-host-cert;
in
{
  imports = [ ./ssh.nix ];

  services.openssh = {
    enable = true;
    settings.PasswordAuthentication = false;
    # Set by zsh in herdr-app so logins from there skip auto-starting herdr.
    settings.AcceptEnv = [ "LC_HERDR_APP" ];
    # The key is placed at install. It is not a credential, because sshd
    # has to start when the bunker cannot be reached.
    hostKeys = [
      {
        path = "/etc/ssh/ssh_host_ed25519_key";
        type = "ed25519";
      }
    ];
    settings.HostCertificate = certificate.path;
  };

  ship.installFiles = {
    "/etc/ssh/ssh_host_ed25519_key" = {
      group = "shared";
      name = "ssh-host-key-${config.networking.hostName}";
    };
    "/etc/ssh/ssh_host_ed25519_key.pub" = {
      group = "shared";
      name = "ssh-host-key-${config.networking.hostName}.public-key";
      mode = "0444";
    };
  };

  services.bunker-creds.files.ssh-host-cert.mode = "0444";

  # sshd starts without the certificate and only logs that it is
  # missing. It therefore does not wait for the file, and picks it up
  # with a reload.
  systemd.paths.ssh-host-cert = {
    wantedBy = [ "multi-user.target" ];
    pathConfig.PathChanged = certificate.path;
  };
  systemd.services.ssh-host-cert = {
    serviceConfig.Type = "oneshot";
    script = "systemctl try-reload-or-restart sshd.service";
  };

  # The public key of the CA is a constant, because known_hosts is built
  # with the system.
  programs.ssh.knownHosts.ssh-ca = {
    certAuthority = true;
    extraHostNames = map (domain: "*.${domain}") fleet.sshd.domains;
    publicKeyFile = ../darwinModules/ssh-ca.pub;
  };
  ship.publicFiles."ssh-ca@public" = ../darwinModules/ssh-ca.pub;
}
