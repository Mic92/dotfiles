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
      bernie.deploy.targetHost = "root@bernie.x";
      blob64.deploy = {
        targetHost = "root@blob64.x";
        forwardAgent = true;
      };
      matchbox.deploy.targetHost = "root@matchbox.x";
      jacquardmachine.deploy.targetHost = "root@jacquardmachine.x";
    };

    instances = {
      emergency-access = {
        module.name = "emergency-access";
        module.input = "clan-core";
        roles.default.tags.nixos = { };
      };

      internet = {
        module.name = "internet";
        module.input = "clan-core";
        roles.default.machines.eve = {
          settings.host = "eve.i";
        };
        roles.default.machines.eva = {
          settings.host = "eva.i";
        };
      };

      tor.roles.server.tags.nixos = { };

      users-root = {
        module.name = "users";
        module.input = "clan-core";
        roles.default.tags.nixos = { };
        roles.default.settings = {
          user = "root";
          prompt = false;
          groups = [ ];
        };
      };

      localbackup-turingmachine = {
        module.name = "localbackup";
        module.input = "clan-core";
        roles.default.machines.turingmachine.settings = {
          targets.hdd = {
            directory = "/backup-2tb/turingmachine";
            mountpoint = "/backup-2tb";
            preMountHook = "localbackup-unlock-hdd";
          };
        };
        roles.default.extraModules = [ ../machines/turingmachine/modules/localbackup.nix ];
      };
    };
  };
}
