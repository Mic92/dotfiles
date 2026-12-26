{ config, kinds, ... }:
{
  # The login password of falk. The group is readable by no host; the laptop
  # only gets the hash.
  groups.user-falk.secrets.password = kinds.passphrase { };
  hosts.falks-laptop.files.falk-password-hash = {
    secret = kinds.passwordHash {
      scope = "host";
      inherit (config.groups.user-falk.secrets) password;
    };
    # Kept on disk like the hash of root, see bunker/users.nix.
    install = "/var/lib/bunker-files/falk-password-hash";
  };
}
