# Clan configuration.
self:
let
  inherit (self.inputs) clan-core nixpkgs;
in
clan-core.lib.clan {
  inherit self;
  pkgsForSystem = system: nixpkgs.legacyPackages.${system};
  meta.name = "mic92";

  inventory = {
    machines = {
      eve.deploy = {
        targetHost = "root@eve.i";
        buildHost = "root@eve.i";
        forwardAgent = true;
      };
      eva.deploy = {
        targetHost = "root@eva.i";
        buildHost = "root@eve.i";
        forwardAgent = true;
      };
      evo = {
        machineClass = "darwin";
        deploy.targetHost = "root@evo.x";
      };
      turingmachine.deploy.targetHost = "root@turingmachine.x";
      falks-laptop.deploy.targetHost = "root@falks-laptop.x";
      blob64.deploy = {
        targetHost = "root@blob64.x";
        forwardAgent = true;
      };
      matchbox.deploy.targetHost = "root@matchbox.x";
      jacquardmachine.deploy.targetHost = "root@jacquardmachine.x";
    };
  };
}
