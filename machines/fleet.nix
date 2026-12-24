# The machines and what they take part in. The NixOS modules and the
# secrets manifest in ../bunker both read this.
rec {
  # The host that runs the secret bunker. `ship install` moves the bunker
  # there from the machine that made it.
  bunker = "eve";

  # What `deploy` of every host starts from.
  defaults.deploy.evaluator = "iets";

  # `deploy` is read by the ship command, see pkgs/ship: `target` is the
  # ssh destination of the host, `buildOn` the machine that builds its
  # system instead of the one that runs the command, and `explicit` keeps
  # a host out of a deploy that names no hosts. `evaluator` is what
  # evaluates the system, "nix" (the default) or "iets", which the
  # machine that evaluates has to have. `send` is what `buildOn`
  # gets: the "derivations" evaluated here (the default), the "flake" to
  # evaluate there, or the "archive" of the flake with all its inputs.
  # `store` is the store that receives it when that is not
  # ssh-ng://<buildOn>, such as a grpc:// one. `buildOn` sends the system
  # to the host, with the keys of our ssh agent if `forwardAgent` is set
  # and with its own otherwise.
  hosts = {
    falks-laptop = {
      tags = [
        "backup"
        "logs"
      ];
      deploy = {
        target = "root@falks-laptop.x";
        explicit = true;
      };
    };
    blob64 = {
      tags = [
        "radicle"
        "ip-update"
      ];
      deploy = {
        target = "root@blob64.x";
        buildOn = "root@eve.i";
        send = "flake";
        forwardAgent = true;
        store = "grpc://eve.thalheim.io:50051";
      };
    };
    dorits-laptop = {
      tags = [
        "backup"
        "logs"
      ];
      deploy = {
        target = "root@dorits-laptop.x";
        explicit = true;
      };
    };
    eva = {
      tags = [
        "backup"
        "logs"
        "radicle"
      ];
      deploy = {
        target = "root@eva.i";
        buildOn = "root@eve.i";
        send = "flake";
        forwardAgent = true;
        store = "grpc://eve.thalheim.io:50051";
      };
    };
    eve = {
      tags = [
        "backup"
        "logs"
      ];
      deploy = {
        target = "root@eve.i";
        buildOn = "root@eve.i";
        send = "flake";
        store = "grpc://eve.thalheim.io:50051";
      };
    };
    jacquardmachine = {
      tags = [
        "backup"
        "logs"
        "workstation"
        "remote-builder"
      ];
      deploy = {
        target = "root@jacquardmachine.x";
      };
    };
    matchbox = {
      tags = [
        "backup"
        "logs"
      ];
      deploy = {
        target = "root@matchbox.x";
        explicit = true;
      };
    };
    turingmachine = {
      tags = [
        "backup"
        "logs"
        "workstation"
        "ip-update"
        "remote-builder"
      ];
      deploy = {
        target = "root@turingmachine.x";
      };
    };
  };

  # Macs that run nix-darwin. `ship update` switches them, the rest of
  # this file does not apply to them.
  darwinHosts = {
    evo.deploy = {
      target = "root@evo.r";
      explicit = true;
    };
  };

  withTag =
    tag: builtins.filter (host: builtins.elem tag hosts.${host}.tags) (builtins.attrNames hosts);

  # A host is reachable as <host>.<domain> for each of these. The names
  # are the principals of its ssh host certificate.
  sshd.domains = [
    # internet
    "i"
    # tincr
    "r"
    "local"
    "thalheim.io"
    # wireguard
    "x"
  ];

  # A mesh over IPv6. Peers connect to every controller, and controllers
  # forward between them. A peer has one address per controller, made of
  # the prefix of the controller and its own suffix.
  wireguard = {
    domain = "x";
    # The bunker group with the preshared key of two members. Both ends
    # have to get the same name, whichever asks.
    pskGroup =
      a: b:
      "wireguard-psk-"
      + builtins.concatStringsSep "-" (
        builtins.sort builtins.lessThan [
          a
          b
        ]
      );
    controllers = {
      eva = {
        endpoint = "eva.i";
        port = 51820;
        prefix = "fd28:387a:2:b100";
      };
      eve = {
        endpoint = "eve.i";
        port = 51821;
        prefix = "fd28:387a:85:2600";
      };
    };
    # `controller` is the one whose prefix is used for <host>.x.
    peers = {
      falks-laptop = {
        suffix = "ca55:fdaf:b12b:3027";
        controller = "eva";
      };
      blob64 = {
        suffix = "79b1:b783:1bf0:b283";
        controller = "eva";
      };
      dorits-laptop = {
        suffix = "d267:fee9:0677:bbc8";
        controller = "eva";
      };
      jacquardmachine = {
        suffix = "88b9:ed4f:c693:7f9b";
        controller = "eva";
      };
      matchbox = {
        suffix = "adf4:a844:26c4:bf91";
        controller = "eva";
      };
      turingmachine = {
        suffix = "f610:15d1:27a3:674b";
        controller = "eve";
      };
    };
  };

  borgbackup = {
    server = "blob64";
    address = "blob64.x";
    directory = "/zdata/borg";
  };
}
