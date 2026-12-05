# eva's lldap is a replica of eve's, so both authelia instances bind with
# the same password. Everything else is separate for each host.
{ kinds, ... }:
let
  secret = kinds.random {
    bytes = 64;
    format = "base64";
    scope = "host";
  };
  # The credential names are those of the authelia module.
  authelia = {
    jwtSecretFile = secret;
    storageEncryptionKeyFile = secret;
    sessionSecretFile = secret;
    ldap-bind-password = kinds.random {
      bytes = 24;
      format = "base64";
    };
  };
in
{
  hosts.eve.consumers.authelia-main = authelia;
  hosts.eva.consumers.authelia-main = authelia;
}
