{ kinds, config, ... }:
{
  # Access token of @nixos-wiki-alert-bot:thalheim.io, stored by hand.
  shared.matrix-hook-token = kinds.external { };

  hosts.eva.consumers.bunker-file-matrix-hook-env.value = kinds.envFile {
    MX_TOKEN = config.shared.matrix-hook-token;
  };
}
