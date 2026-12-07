# Every host is reachable by ssh through an onion service. Its address is
# the secret `value.hostname` next to the key, see bunker/tor.nix.
{ config, ... }:
{
  services.tor = {
    enable = true;
    relay.onionServices.fleet = {
      version = 3;
      map = [
        {
          port = 22;
          target.port = 22;
        }
      ];
      secretKey = config.services.bunker-creds.files.tor-onion-key.path;
    };
  };
  services.bunker-creds.files.tor-onion-key.restartUnits = [ "tor" ];
}
