# The system of every machine in ../ship.nix, from machines/<name>.
{ inputs, self }:
let
  inherit (inputs.nixpkgs) lib;
in
inputs.ship.lib.mkFleet {
  root = ../.;
  inherit inputs;
  specialArgs = {
    inherit inputs self;
    site = import ../site.nix;
  };
  modules =
    { name, class, ... }:
    [ ./${name}/configuration.nix ]
    ++ lib.optional (class == "nixos") inputs.disko.nixosModules.default
    ++ lib.optional (builtins.pathExists ./${name}/disko.nix) ./${name}/disko.nix;
  bunkerModules = [ ../bunker ];
}
