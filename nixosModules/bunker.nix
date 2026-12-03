# Units get their secrets from the secret bunker as systemd credentials.
{ self, ... }:
let
  secrets = self.inputs.secret-bunker-iroh.lib.evalSecrets { modules = [ ../bunker ]; };
in
{
  imports = [ self.inputs.secret-bunker-iroh.nixosModules.bunker-creds ];
  services.bunker-creds = {
    enable = true;
    secrets = secrets.policy;
  };
}
