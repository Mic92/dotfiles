{ config, pkgs, ... }:
let
  listenPort = 51820;
in
{
  environment.systemPackages = with pkgs; [ wireguard-tools ];
  networking.firewall.allowedUDPPorts = [ listenPort ];

  # The key is stored by hand in the secret bunker.
  services.bunker-creds.files.wg-sicily-private-key = {
    credentials = [ "private-key@wg-sicily" ];
    restartUnits = [ "wireguard-wg-sicily" ];
  };

  networking.wireguard.interfaces.wg-sicily = {
    inherit listenPort;
    ips = [ "fd98:c3d0:bec8:0::1/64" ];

    privateKeyFile = config.services.bunker-creds.files.wg-sicily-private-key.path;
    peers = [
      {
        allowedIPs = [ "fd98:c3d0:bec8:0::2/128" ];
        publicKey = "RTOE/69lnlAFwIXiFJAn+Q90ON4TfFdu417yJcpCjCM=";
      }
    ];
  };
}
