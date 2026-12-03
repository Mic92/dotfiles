{
  pkgs,
  config,
  self,
  ...
}:
let
  ldapConfig = {
    vaultwarden_url = "https://bitwarden.thalheim.io";
    vaultwarden_admin_token = "@ADMIN_TOKEN@";
    ldap_host = "localhost";
    ldap_port = 3890;
    ldap_bind_dn = "uid=vaultwarden,ou=people,dc=eve";
    ldap_bind_password = "@LDAP_PASSWORD@";
    ldap_search_base_dn = "ou=people,dc=eve";
    ldap_search_filter = "(&(memberOf=cn=vaultwarden,ou=groups,dc=eve))";
    ldap_sync_interval_seconds = 3600;
  };

  ldapConfigFile =
    pkgs.runCommand "config.toml"
      {
        buildInputs = [ pkgs.remarshal ];
        preferLocalBuild = true;
      }
      ''
        remarshal -if json -of toml \
        < ${pkgs.writeText "config.json" (builtins.toJSON ldapConfig)} \
        > $out
      '';
in
{
  # Vars generator for vaultwarden secrets
  services.lldap.ensureGroups = [ "vaultwarden" ];
  services.lldap.ensureUsers.vaultwarden = {
    passwordFile = "/run/credentials/lldap-ensure.service/ldap-password@vaultwarden_ldap";
    groups = [ "lldap_strict_readonly" ];
  };
  services.lldap.ensureUsers.bitwarden = {
    email = "bitwarden@thalheim.io";
    passwordFile = "/run/credentials/lldap-ensure.service/password@vaultwarden-smtp";
    groups = [ "mail" ];
  };

  services.vaultwarden = {
    enable = true;
    dbBackend = "postgresql";
    config = {
      domain = "https://bitwarden.thalheim.io";
      signupsAllowed = false;
      rocketPort = 3011;
      databaseUrl = "postgresql://vaultwarden@%2Frun%2Fpostgresql/bitwarden_rs";
      enableDbWal = "false";
      websocketEnabled = true;
      smtpHost = "mail.thalheim.io";
      smtpFrom = "bitwarden@thalheim.io";
      smtpUsername = "bitwarden@thalheim.io";
    };
  };

  systemd.services.vaultwarden.serviceConfig = {
    EnvironmentFile = [ config.services.bunker-creds.files.vaultwarden-env.path ];
  };
  # SMTP_PASSWORD and the hash of the admin token.
  services.bunker-creds.files.vaultwarden-env = {
    credentials = [
      "env@vaultwarden-smtp"
      "admin-token.env@vaultwarden_ldap"
    ];
    restartUnits = [ "vaultwarden" ];
  };

  systemd.services.vaultwarden_ldap = {
    wantedBy = [ "multi-user.target" ];

    preStart = ''
      sed \
        -e "s=@LDAP_PASSWORD@=$(<"$CREDENTIALS_DIRECTORY/ldap-password")=" \
        -e "s=@ADMIN_TOKEN@=$(<"$CREDENTIALS_DIRECTORY/admin-token")=" \
        ${ldapConfigFile} \
        > /run/vaultwarden_ldap/config.toml
    '';

    serviceConfig = {
      Restart = "on-failure";
      RestartSec = "2s";
      ExecStart = "${
        self.packages.${pkgs.stdenv.hostPlatform.system}.vaultwarden_ldap
      }/bin/vaultwarden_ldap";
      Environment = "CONFIG_PATH=/run/vaultwarden_ldap/config.toml";

      RuntimeDirectory = [ "vaultwarden_ldap" ];
      User = "vaultwarden_ldap";
    };
  };

  services.nginx = {
    virtualHosts."bitwarden.thalheim.io" = {
      useACMEHost = "thalheim.io";
      forceSSL = true;
      extraConfig = ''
        client_max_body_size 128M;
      '';
      locations."/" = {
        proxyPass = "http://localhost:3011";
        proxyWebsockets = true;
      };
      locations."/notifications/hub" = {
        proxyPass = "http://localhost:3012";
        proxyWebsockets = true;
      };
      locations."/notifications/hub/negotiate" = {
        proxyPass = "http://localhost:3011";
        proxyWebsockets = true;
      };
    };
  };

  users.users.vaultwarden_ldap = {
    isSystemUser = true;
    group = "vaultwarden_ldap";
  };

  users.groups.vaultwarden_ldap = { };
}
