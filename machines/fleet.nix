# The machines and what they take part in. The NixOS modules and the
# secrets manifest in ../bunker both read this.
rec {
  hosts = {
    bernie.tags = [
      "backup"
      "logs"
      "ip-update"
      "remote-builder"
    ];
    blob64.tags = [
      "radicle"
      "ip-update"
    ];
    dorits-laptop.tags = [
      "backup"
      "logs"
    ];
    eva.tags = [
      "backup"
      "logs"
      "radicle"
    ];
    eve.tags = [
      "backup"
      "logs"
    ];
    jacquardmachine.tags = [
      "backup"
      "logs"
      "workstation"
      "remote-builder"
    ];
    matchbox.tags = [
      "backup"
      "logs"
    ];
    turingmachine.tags = [
      "backup"
      "logs"
      "workstation"
      "ip-update"
      "remote-builder"
    ];
  };

  withTag =
    tag: builtins.filter (host: builtins.elem tag hosts.${host}.tags) (builtins.attrNames hosts);

  # A host is reachable as <host>.<domain> for each of these. The names
  # are the principals of its ssh host certificate.
  sshd.domains = [
    "clan"
    "i"
    "r"
    "local"
    "onion"
    "thalheim.io"
  ];

  # A mesh over IPv6. Peers connect to every controller, and controllers
  # forward between them. A peer has one address per controller, made of
  # the prefix of the controller and its own suffix.
  wireguard = {
    domain = "x";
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
      bernie = {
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
