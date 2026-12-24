# An icon on the desktop for the network drive of matchbox. KDE asks for the
# password of the samba user once and keeps it in the wallet.
{
  config,
  lib,
  pkgs,
  ...
}:
let
  icon = pkgs.writeText "matchbox.desktop" ''
    [Desktop Entry]
    Type=Link
    Name=matchbox
    Icon=network-workgroup
    URL=smb://thalheim@matchbox.x/public
  '';
in
{
  options.services.matchbox-share.users = lib.mkOption {
    type = lib.types.listOf lib.types.str;
    default = [ ];
    description = "Users that get the icon";
  };

  # The desktop is named after the language of the user.
  config.systemd.tmpfiles.rules = lib.concatMap (user: [
    "d /home/${user}/Desktop 0755 ${user} users -"
    "d /home/${user}/Schreibtisch 0755 ${user} users -"
    "L+ /home/${user}/Desktop/matchbox.desktop - - - - ${icon}"
    "L+ /home/${user}/Schreibtisch/matchbox.desktop - - - - ${icon}"
  ]) config.services.matchbox-share.users;
}
