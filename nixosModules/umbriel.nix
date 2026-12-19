# Noctalia's own compositor and file manager, installed next to niri
# (../niri) so either session can be picked in the greeter.
{ pkgs, ... }:
{
  programs.umbriel.enable = true;

  environment.systemPackages = [ pkgs.luciole ];

  # umbriel-portals.conf prefers luciole's file chooser when it is registered.
  xdg.portal.extraPortals = [ pkgs.luciole ];
}
