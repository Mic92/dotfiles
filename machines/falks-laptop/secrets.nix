{ config, kinds, ... }:
{
  # The login password of falk. The group is readable by no host; the laptop
  # only gets the hash.
  groups.user-falk.secrets.password = kinds.passphrase { };
  hosts.falks-laptop.consumers.bunker-file-falk-password-hash.value = kinds.passwordHash {
    scope = "host";
    inherit (config.groups.user-falk.secrets) password;
  };
}
