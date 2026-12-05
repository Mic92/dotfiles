# Passwords of root, for the console, and of the emergency shell of the
# initrd. The passwords are in groups that no host can read. A host only
# gets the hash.
{
  config,
  fleet,
  lib,
  kinds,
  ...
}:
{
  groups = {
    root-password.secrets = lib.mapAttrs (_: _: kinds.passphrase { }) fleet.hosts;
  }
  # The hash is part of the initrd and therefore committed in
  # nixosModules/emergency-access. After a new password is generated, the
  # file has to be updated from `public/emergency-access-<host>`.
  // lib.mapAttrs' (
    host: _:
    lib.nameValuePair "emergency-access-${host}" {
      secrets = {
        password = kinds.passphrase { };
        hash = kinds.passwordHash {
          inherit (config.groups."emergency-access-${host}".secrets) password;
          publish.value = "public";
        };
      };
    }
  ) fleet.hosts;

  hosts = lib.mapAttrs (host: _: {
    consumers.bunker-file-root-password-hash.value = kinds.passwordHash {
      scope = "host";
      password = config.groups.root-password.secrets.${host};
    };
  }) fleet.hosts;
}
