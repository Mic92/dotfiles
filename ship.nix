# The machines, for the ship command and for my modules, which get this as
# `fleet`. The keys are explained in docs/config.md of numtide/ship.
# What only my modules read is in ./site.nix.
{
  bunker = {
    host = "eve";
    admins = [ "joerg" ];
    # eve. Without an address, hosts find the bunker by its id through the
    # public iroh relays.
    address = [ "135.181.61.171:4433" ];
  };

  evaluator = "iets";

  # eve evaluates the flake itself and sends the system on with my keys.
  builders.eve = {
    host = "root@eve.i";
    store = "grpc://eve.thalheim.io:50051";
    send = "flake";
    forwardAgent = true;
  };

  machines = {
    falks-laptop = {
      target = "root@falks-laptop.x";
      explicit = true;
      tags = [
        "backup"
        "logs"
      ];
    };
    blob64 = {
      target = "root@blob64.x";
      builder = "eve";
      tags = [
        "radicle"
        "ip-update"
      ];
    };
    dorits-laptop = {
      target = "root@dorits-laptop.x";
      explicit = true;
      tags = [
        "backup"
        "logs"
      ];
    };
    eva = {
      target = "root@eva.i";
      builder = "eve";
      tags = [
        "backup"
        "logs"
        "radicle"
      ];
    };
    eve = {
      target = "root@eve.i";
      builder = "eve";
      tags = [
        "backup"
        "logs"
      ];
    };
    jacquardmachine = {
      target = "root@jacquardmachine.x";
      tags = [
        "backup"
        "logs"
        "workstation"
        "remote-builder"
      ];
    };
    matchbox = {
      target = "root@matchbox.x";
      explicit = true;
      tags = [
        "backup"
        "logs"
      ];
    };
    turingmachine = {
      target = "root@turingmachine.x";
      tags = [
        "backup"
        "logs"
        "workstation"
        "ip-update"
        "remote-builder"
      ];
    };
    # Tags are for NixOS, so far. Most of them would give a Mac secrets
    # that nothing there reads.
    evo = {
      class = "darwin";
      target = "root@evo.r";
      explicit = true;
    };
  };
}
