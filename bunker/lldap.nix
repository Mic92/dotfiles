# The key seed is shared between eve and eva, because eva gets a copy of
# eve's database and the password records only work with the same seed.
{ kinds, config, ... }:
let
  lldap = {
    key-seed = kinds.random { };
    jwt-secret = kinds.random { };
    admin-password = kinds.passphrase { };
  };
in
{
  hosts.eve.consumers.lldap = lldap;
  hosts.eva.consumers.lldap = lldap;
  hosts.eve.consumers.lldap-ensure."admin-password@lldap" =
    config.hosts.eve.consumers.lldap.admin-password;
}
