{ config, pkgs, ... }:
{
  services.nextcloud = {
    enable = true;
    hostName = "cloud.thalheim.io";
    https = true;

    caching.apcu = true;

    package = pkgs.nextcloud35;

    config = {
      dbtype = "pgsql";
      dbname = "nextcloud";
      dbuser = "nextcloud";
      dbhost = "/run/postgresql";
    };

    settings.trusted_domains = [ "pim.devkid.net" ];
    settings.dbtableprefix = "oc_";

    poolSettings = {
      "pm" = "ondemand";
      "pm.max_children" = 32;
      "pm.process_idle_timeout" = "10s";
      "pm.max_requests" = 500;
    };
  };

  # LDAP configuration will be applied via occ commands
  systemd.services.nextcloud-ldap-config = {
    after = [ "nextcloud-setup.service" ];
    wantedBy = [ "multi-user.target" ];
    script = ''
      # Set LDAP configuration (using default configuration ID)
      ${config.services.nextcloud.occ}/bin/nextcloud-occ ldap:set-config "" ldapHost "127.0.0.1"
      ${config.services.nextcloud.occ}/bin/nextcloud-occ ldap:set-config "" ldapPort "3890"
      ${config.services.nextcloud.occ}/bin/nextcloud-occ ldap:set-config "" ldapAgentName "uid=nextcloud,ou=people,dc=eve"
      ${config.services.nextcloud.occ}/bin/nextcloud-occ ldap:set-config "" ldapAgentPassword "$(cat "$CREDENTIALS_DIRECTORY/ldap-password")"
      ${config.services.nextcloud.occ}/bin/nextcloud-occ ldap:set-config "" ldapBase "dc=eve"
      ${config.services.nextcloud.occ}/bin/nextcloud-occ ldap:set-config "" ldapBaseUsers "ou=people,dc=eve"
      ${config.services.nextcloud.occ}/bin/nextcloud-occ ldap:set-config "" ldapUserFilter "(memberOf=cn=nextcloud,ou=groups,dc=eve)"
      ${config.services.nextcloud.occ}/bin/nextcloud-occ ldap:set-config "" ldapUserDisplayName "cn"
      ${config.services.nextcloud.occ}/bin/nextcloud-occ ldap:set-config "" ldapEmailAttribute "mail"
      ${config.services.nextcloud.occ}/bin/nextcloud-occ ldap:set-config "" ldapLoginFilter "(&(memberOf=cn=nextcloud,ou=groups,dc=eve)(mail=%uid))"
      ${config.services.nextcloud.occ}/bin/nextcloud-occ ldap:set-config "" ldapExpertUsernameAttr "mail"
      ${config.services.nextcloud.occ}/bin/nextcloud-occ ldap:set-config "" ldapExpertUUIDUserAttr "entryuuid"
      ${config.services.nextcloud.occ}/bin/nextcloud-occ ldap:set-config "" ldapQuotaDefault "10000000000"
      ${config.services.nextcloud.occ}/bin/nextcloud-occ ldap:set-config "" ldapConfigurationActive "1"

      # Enable LDAP app
      ${config.services.nextcloud.occ}/bin/nextcloud-occ app:enable user_ldap || true
    '';
    serviceConfig = {
      Type = "oneshot";
      User = "nextcloud";
      RemainAfterExit = true;
    };
  };

  services.lldap.ensureGroups = [ "nextcloud" ];
  services.lldap.ensureUsers.nextcloud = {
    email = "nextcloud@thalheim.io";
    passwordFile = "/run/credentials/lldap-ensure.service/ldap-password@nextcloud-ldap-config";
    groups = [
      "lldap_strict_readonly"
      "mail"
    ];
  };

  services.nginx.virtualHosts."cloud.thalheim.io" = {
    useACMEHost = "thalheim.io";
    forceSSL = true;
    serverAliases = [ "pim.devkid.net" ];
  };
}
