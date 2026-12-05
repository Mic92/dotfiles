{ config, ... }:
{
  imports = [
    ./private.nix
    ./dave.nix
    ./http-sd.nix
    ./krebs.nix
    ./nixos-wiki-infra.nix
    ./uni.nix
  ];

  services.bunker-creds.files.telegraf-env.restartUnits = [ "telegraf" ];
  services.telegraf.environmentFiles = [ config.services.bunker-creds.files.telegraf-env.path ];
}
