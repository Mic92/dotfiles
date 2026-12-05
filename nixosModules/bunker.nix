# Units get their secrets from the secret bunker as systemd credentials.
{
  config,
  lib,
  self,
  ...
}:
let
  secrets = self.inputs.secret-bunker-iroh.lib.evalSecrets {
    modules = [
      ../bunker
      { _module.args.inputs = self.inputs; }
    ];
  };
  host = config.networking.hostName;
in
{
  imports = [
    self.inputs.secret-bunker-iroh.nixosModules.bunker-creds
    ./ship-options.nix
  ];

  config = {
    services.bunker-creds = {
      enable = true;
      secrets = secrets.policy;
      # A new host evaluates before its files are written.
      pinned = lib.filterAttrs (_: builtins.pathExists) config.ship.publicFiles;
    };

    # The key with which the host reads its secrets, see `provisionKey`
    # in bunker/default.nix.
    ship.installFiles."/var/lib/bunker-creds/identity.key" = {
      group = "hostkeys";
      name = host;
    };
  };
}
