# The key of the onion service through which a host is reachable by ssh,
# see nixosModules/tor.nix. The second output is the onion address.
{
  fleet,
  lib,
  mkKind,
  pkgs,
  ...
}:
{
  hosts = lib.mapAttrs (_: _: {
    consumers.bunker-file-tor-onion-key.value = mkKind {
      scope = "host";
      outputs = [
        "value"
        "hostname"
      ];
      runtimeInputs = [ pkgs.tor ];
      # tor writes the key when it starts, and is stopped right after.
      script = ''
        printf 'DataDirectory ./data\nSocksPort 0\nHiddenServiceDir ./hs\nHiddenServicePort 80 127.0.0.1:80\n' > torrc
        timeout 2 tor -f torrc || :
        mv hs/hs_ed25519_secret_key "$out/value"
        mv hs/hostname "$out/hostname"
      '';
    };
  }) fleet.hosts;
}
