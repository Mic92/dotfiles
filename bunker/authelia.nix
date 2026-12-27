# eva's lldap is a replica of eve's, so both authelia instances bind with
# the same password. Everything else is separate for each host.
{ config, kinds, ... }:
let
  secret = kinds.random {
    bytes = 64;
    format = "base64";
  };
  # The credential names are those of the authelia module.
  authelia = {
    jwtSecretFile = secret;
    storageEncryptionKeyFile = secret;
    sessionSecretFile = secret;
    inherit (config.groups.authelia-main.secrets) ldap-bind-password;
  };
in
{
  groups.authelia-main.secrets.ldap-bind-password = kinds.random {
    bytes = 24;
    format = "base64";
  };

  hosts.eve.consumers.authelia-main = authelia;
  hosts.eva.consumers.authelia-main = authelia;
}
