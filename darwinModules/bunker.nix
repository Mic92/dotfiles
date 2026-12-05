# A Mac gets its secrets from the secret bunker as files, because launchd
# cannot hand a credential to a service.
{ config, self, ... }:
let
  secrets = self.inputs.secret-bunker-iroh.lib.evalSecrets {
    modules = [
      ../bunker
      { _module.args.inputs = self.inputs; }
    ];
  };
in
{
  imports = [
    self.inputs.secret-bunker-iroh.darwinModules.bunker-creds
    ../nixosModules/ship-options.nix
  ];

  services.bunker-creds = {
    enable = true;
    secrets = secrets.policy;
  };

  # The key with which the host reads its secrets, see `provisionKey` in
  # bunker/default.nix. `ship secrets push` brings it.
  ship.installFiles."/var/lib/bunker-creds/identity.key" = {
    group = "hostkeys";
    name = config.networking.hostName;
  };
}
