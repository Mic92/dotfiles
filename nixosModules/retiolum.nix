{
  # tincr-retiolum loads the file as the credential ed25519_key, which the
  # secret bunker generates, see bunker/retiolum.nix.
  networking.retiolum.ed25519PrivateKeyFile = "/run/bunker-creds.sock";

  services.tincr.networks.retiolum.extraConfig = ''
    StrictSubnets = yes
    DhtDiscovery = yes
    UPnP = yes
  '';
}
