# The machines and what they take part in. The NixOS modules and the
# secrets manifest in ../bunker both read this.
rec {
  hosts = {
    bernie.tags = [ "backup" ];
    blob64.tags = [ ];
    dorits-laptop.tags = [ "backup" ];
    eva.tags = [ "backup" ];
    eve.tags = [ "backup" ];
    jacquardmachine.tags = [ "backup" ];
    matchbox.tags = [ "backup" ];
    turingmachine.tags = [ "backup" ];
  };

  withTag =
    tag: builtins.filter (host: builtins.elem tag hosts.${host}.tags) (builtins.attrNames hosts);

  borgbackup = {
    server = "blob64";
    address = "blob64.x";
    directory = "/zdata/borg";
  };
}
