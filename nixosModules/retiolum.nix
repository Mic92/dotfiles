{
  config,
  lib,
  pkgs,
  self,
  ...
}:
let
  # The host files of the secret bunker, see bunker/retiolum.nix. The ones
  # this system was built with are used until they arrive.
  fromBunker = config.services.bunker-creds.files.retiolum-hosts;
  built = pkgs.writeText "retiolum-hosts.json" (
    builtins.toJSON config.services.tincr.networks.retiolum.hosts
  );
  hosts = "/run/retiolum-hosts";
  sync = self.packages.${pkgs.stdenv.hostPlatform.system}.retiolum-hosts-sync;
in
{
  # tincr-retiolum loads the file as the credential ed25519_key, which the
  # secret bunker generates, see bunker/retiolum.nix.
  networking.retiolum.ed25519PrivateKeyFile = "/run/bunker-creds.sock";

  services.tincr.networks.retiolum.extraConfig = ''
    StrictSubnets = yes
    DhtDiscovery = yes
    UPnP = yes
  '';

  environment.etc."tinc/retiolum/hosts".source = lib.mkForce hosts;

  services.bunker-creds.files.retiolum-hosts = {
    credentials = [ "retiolum-hosts@public" ];
    mode = "0444";
  };

  systemd.services.retiolum-hosts = {
    description = "Host files of retiolum";
    requiredBy = [ "tincr-retiolum.service" ];
    # A switch runs it again, for a tincd that keeps running.
    wantedBy = [ "multi-user.target" ];
    before = [ "tincr-retiolum.service" ];
    serviceConfig.Type = "oneshot";
    script = ''
      changed=$(${sync}/bin/retiolum-hosts-sync ${config.networking.retiolum.nodename} ${hosts} ${fromBunker.path} ${built})
      # tincd is not running yet when this is started for it.
      if [[ -n $changed ]] && systemctl is-active --quiet tincr-retiolum.service; then
        systemctl reload --no-block tincr-retiolum.service
      fi
    '';
  };
  systemd.paths.retiolum-hosts = {
    wantedBy = [ "multi-user.target" ];
    pathConfig.PathChanged = fromBunker.path;
  };
}
