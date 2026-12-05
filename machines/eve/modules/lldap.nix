{ config, ... }:
{
  imports = [
    ../../../nixosModules/lldap
    ../../../nixosModules/lldap/sync-primary.nix
    ../../../nixosModules/lldap/ensure.nix
  ];

  services.lldap.ensureUsers.alertmanager = {
    email = "alertmanager@thalheim.io";
    passwordFile = "/run/credentials/lldap-ensure.service/password@alertmanager";
    groups = [ "mail" ];
  };

  # Service-specific groups live next to their service. prometheus is
  # consumed by authelia on eva, whose lldap is a read-only replica.
  services.lldap.ensureGroups = [
    "admins"
    "prometheus"
  ];

  services.lldap.ensureUsers.lldap = {
    email = "lldap@thalheim.io";
    passwordFile = "/run/credentials/lldap-ensure.service/password@lldap-smtp";
    groups = [ "mail" ];
  };

  services.lldap.ensureUsers.authelia = {
    email = "authelia@thalheim.io";
    passwordFile = "/run/credentials/lldap-ensure.service/ldap-bind-password@authelia-main";
    groups = [
      "lldap_password_manager"
      "mail"
    ];
  };

  services.lldap.settings.http_url = "https://lldap.thalheim.io";

  services.lldap.environment = {
    LLDAP_SMTP_OPTIONS__ENABLE_PASSWORD_RESET = "true";
    LLDAP_SMTP_OPTIONS__SERVER = "mail.thalheim.io";
    LLDAP_SMTP_OPTIONS__PORT = "587";
    LLDAP_SMTP_OPTIONS__SMTP_ENCRYPTION = "STARTTLS";
    LLDAP_SMTP_OPTIONS__USER = "lldap@thalheim.io";
    LLDAP_SMTP_OPTIONS__FROM = "LLDAP <lldap@thalheim.io>";
  };

  # Self-service password reset emails. Only on eve: eva's database is an
  # overwritten replica, resets there would be lost.
  systemd.services.lldap.serviceConfig.EnvironmentFile = [
    config.services.bunker-creds.files.lldap-smtp-env.path
  ];
  services.bunker-creds.files.lldap-smtp-env = {
    credentials = [ "env@lldap-smtp" ];
    restartUnits = [ "lldap" ];
  };

  services.nginx.virtualHosts."lldap.thalheim.io" = {
    useACMEHost = "thalheim.io";
    forceSSL = true;
    locations."/".extraConfig = "proxy_pass http://localhost:17170;";
    locations."/auth/reset/".extraConfig = ''
      limit_req zone=reset burst=3 nodelay;
      proxy_pass http://localhost:17170;
    '';
    locations."= /auth/simple/login".extraConfig = ''
      limit_req zone=login burst=10 nodelay;
      proxy_pass http://localhost:17170;
    '';
  };
}
