# lldap with a patch to accept password hashes imported from OpenLDAP,
# upgrading them to OPAQUE records on first bind (see patches/).
#
# The key_seed is shared between eve and eva: the replica receives a copy
# of the primary's database (see sync-primary.nix/sync-replica.nix) and
# the password records are only usable with the same key.
{ pkgs, ... }:
let
  lldap = pkgs.lldap.overrideAttrs (old: {
    patches = (old.patches or [ ]) ++ [
      ./patches/0001-Accept-imported-legacy-password-hashes-upgrade-to-OP.patch
    ];
    cargoHash = "sha256-Ik8IZnADCcpn0WBfptHi7sf0uREJjOE2jCV8LP/EyBE=";
  });
  credentialsDir = "/run/credentials/lldap.service";
in
{
  services.lldap = {
    enable = true;
    package = lldap;
    database.type = "postgresql";
    environment = {
      LLDAP_KEY_SEED_FILE = "${credentialsDir}/key-seed";
      LLDAP_JWT_SECRET_FILE = "${credentialsDir}/jwt-secret";
      LLDAP_LDAP_USER_PASS_FILE = "${credentialsDir}/admin-password";
    };
    settings = {
      ldap_base_dn = "dc=eve";
      force_ldap_user_pass_reset = "always";
    };
  };

  # The credentials are declared in bunker/lldap.nix.

  networking.firewall.interfaces."tinc.retiolum".allowedTCPPorts = [
    3890 # ldap
    17170 # web ui
  ];
}
