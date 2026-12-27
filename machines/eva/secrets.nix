{ kinds, config, ... }:
{
  # Access token of @nixos-wiki-alert-bot:thalheim.io, stored by hand.
  shared.matrix-hook-token = kinds.external { };

  # eve only accepts this key for a dump of the lldap database. Its public
  # key is nixosModules/lldap/sync-key.pub.
  groups.lldap-sync.secrets.key = kinds.sshKey { publish.public-key = "public"; };
  hosts.eva.consumers.lldap-sync = config.groups.lldap-sync.secrets;

  # Stored by hand:
  #   telegraf-env       variables for the telegraf configuration
  #   alertmanager-tokens  variables with the pushover and telegram tokens
  #   loki-htpasswd      htpasswd with one entry per log shipper
  hosts.eva.files = {
    telegraf-env = kinds.external { };
    alertmanager-tokens = kinds.external { };
    loki-htpasswd = kinds.external { };
  };

  hosts.eva.files.matrix-hook-env = kinds.envFile {
    MX_TOKEN = config.shared.matrix-hook-token;
  };
}
