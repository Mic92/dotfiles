# Facts about my network that several modules share. The modules of the
# machines and of ./bunker get this as `site`. The machines themselves are
# in ./ship.nix.
{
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
