{ kinds, config, ... }:
{
  # Access token of @nixos-wiki-alert-bot:thalheim.io, stored by hand.
  shared.matrix-hook-token = kinds.external { };

  # eve only accepts this key for a dump of the lldap database. Its public
  # key is nixosModules/lldap/sync-key.pub.
  hosts.eva.consumers.lldap-sync.key = kinds.sshKey { publish.public-key = "public"; };

  hosts.eva.consumers.bunker-file-matrix-hook-env.value = kinds.envFile {
    MX_TOKEN = config.shared.matrix-hook-token;
  };
}
