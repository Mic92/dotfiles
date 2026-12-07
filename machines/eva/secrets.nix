{ kinds, config, ... }:
{
  # Access token of @nixos-wiki-alert-bot:thalheim.io, stored by hand.
  shared.matrix-hook-token = kinds.external { };

  # eve only accepts this key for a dump of the lldap database. Its public
  # key is nixosModules/lldap/sync-key.pub.
  hosts.eva.consumers.lldap-sync.key = kinds.sshKey { publish.public-key = "public"; };

  # Stored by hand, each with host scope:
  #   telegraf-env       variables for the telegraf configuration
  #   alertmanager-tokens  variables with the pushover and telegram tokens
  #   loki-htpasswd      htpasswd with one entry per log shipper
  hosts.eva.consumers = {
    bunker-file-telegraf-env.value = kinds.external { scope = "host"; };
    bunker-file-alertmanager-tokens.value = kinds.external { scope = "host"; };
    bunker-file-loki-htpasswd.value = kinds.external { scope = "host"; };
  };

  hosts.eva.consumers.bunker-file-matrix-hook-env.value = kinds.envFile {
    MX_TOKEN = config.shared.matrix-hook-token;
  };
}
