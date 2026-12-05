# Phantun clients for WireGuard tunnels
# Connects to eve/eva's phantun servers and exposes local UDP endpoints
{
  imports = [ ../../../nixosModules/phantun ];

  # Phantun client for eve
  services.phantun.client.eve-wg = {
    enable = true;
    localUdp = "127.0.0.1:51821"; # Local UDP endpoint for eve
    remoteAddress = "135.181.61.171:4567"; # Eve's public IP (phantun uses TCP)
    interface = "enp4s0"; # 2.5G port
    tun = "phantun0";
    tunLocalAddress = "192.168.200.1";
    tunPeerAddress = "192.168.200.2";
  };

  # Phantun client for eva
  services.phantun.client.eva-wg = {
    enable = true;
    localUdp = "127.0.0.1:51822"; # Local UDP endpoint for eva
    remoteAddress = "116.203.179.132:4568"; # Eva's public IP (phantun uses TCP)
    interface = "enp4s0"; # 2.5G port
    tun = "phantun1";
    tunLocalAddress = "192.168.202.1";
    tunPeerAddress = "192.168.202.2";
  };

  # Reach the controllers through the phantun tunnels.
  networking.wireguardMesh.endpoints = {
    eva = "127.0.0.1:51822";
    eve = "127.0.0.1:51821";
  };
}
