# The key seed is shared between eve and eva, because eva gets a copy of
# eve's database and the password records only work with the same seed.
{ kinds, config, ... }:
let
  inherit (config.groups.lldap) secrets;
in
{
  groups.lldap.secrets = {
    key-seed = kinds.random { };
    jwt-secret = kinds.random { };
    admin-password = kinds.passphrase { };
  };

  hosts.eve.consumers.lldap = secrets;
  hosts.eva.consumers.lldap = secrets;
  hosts.eve.consumers.lldap-ensure."admin-password@lldap" = secrets.admin-password;
}
