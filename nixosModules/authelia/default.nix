# Shared Authelia configuration
# Import this module and set services.authelia.instances.main.enable = true
{
  config,
  lib,
  ...
}:
{
  services.authelia.instances.main = {
    # The module passes these on as credentials of the unit, which the
    # secret bunker fills.
    secrets = {
      jwtSecretFile = "/run/bunker-creds.sock";
      storageEncryptionKeyFile = "/run/bunker-creds.sock";
      sessionSecretFile = "/run/bunker-creds.sock";
    };

    environmentVariables.AUTHELIA_AUTHENTICATION_BACKEND_LDAP_PASSWORD_FILE = "%d/ldap-bind-password";

    settings = {
      default_2fa_method = lib.mkDefault "totp";

      webauthn = {
        disable = lib.mkDefault false;
        enable_passkey_login = lib.mkDefault true;
        # Passkey login with user verification counts as full 2FA, so no
        # second factor prompt is needed after signing in with a passkey.
        experimental_enable_passkey_uv_two_factors = lib.mkDefault true;
        selection_criteria = {
          discoverability = lib.mkDefault "required";
          user_verification = lib.mkDefault "required";
        };
        display_name = lib.mkDefault "Authelia";
        attestation_conveyance_preference = lib.mkDefault "indirect";
        timeout = lib.mkDefault "60s";
      };

      storage.postgres = {
        address = lib.mkDefault "unix:///run/postgresql";
        database = lib.mkDefault "authelia-main";
        username = lib.mkDefault "authelia-main";
      };

      authentication_backend.ldap = {
        implementation = lib.mkDefault "lldap";
        address = lib.mkDefault "ldap://localhost:3890";
        base_dn = lib.mkDefault "dc=eve";
        user = lib.mkDefault "uid=authelia,ou=people,dc=eve";
        start_tls = lib.mkDefault false;

        users_filter = lib.mkDefault "(&(objectClass=person)({username_attribute}={input}))";

        # mail as session username: ACL rules, OIDC subjects and
        # Remote-User headers assume email addresses.
        attributes = {
          username = lib.mkDefault "mail";
          display_name = lib.mkDefault "cn";
        };

        groups_filter = lib.mkDefault "(&(objectClass=groupOfNames)(member={dn}))";
      };

      access_control.default_policy = lib.mkDefault "deny";

      # Dummy rule: in Authelia 4.39 the WebAuthn/passkey registration UI
      # is hidden unless at least one policy requires two_factor. This
      # domain serves nothing; the rule only unlocks the settings panel.
      access_control.rules = [
        {
          domain = "2fa-dummy.thalheim.io";
          policy = "two_factor";
        }
      ];
    };
  };

  # PostgreSQL database for Authelia (only when authelia is enabled)
  services.postgresql = lib.mkIf config.services.authelia.instances.main.enable {
    enable = true;
    ensureDatabases = [ "authelia-main" ];
    ensureUsers = [
      {
        name = "authelia-main";
        ensureDBOwnership = true;
      }
    ];
  };
}
