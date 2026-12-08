# The system of every host in ./fleet.nix, from machines/<name>.
self:
let
  inherit (self.inputs) nixpkgs nix-darwin disko;
  inherit (nixpkgs) lib;
  fleet = import ./fleet.nix;

  nixosMachine =
    name:
    nixpkgs.lib.nixosSystem {
      specialArgs = { inherit self; };
      modules = [
        disko.nixosModules.default
        ./${name}/configuration.nix
        {
          networking.hostName = lib.mkDefault name;
          hardware.facter.reportPath = lib.mkIf (builtins.pathExists ./${name}/facter.json) ./${name}/facter.json;
        }
      ]
      ++ lib.optional (builtins.pathExists ./${name}/disko.nix) ./${name}/disko.nix;
    };

  darwinMachine =
    name:
    nix-darwin.lib.darwinSystem {
      specialArgs = { inherit self; };
      modules = [
        ./${name}/configuration.nix
        { networking.hostName = lib.mkDefault name; }
      ];
    };
in
{
  nixosConfigurations = lib.mapAttrs (name: _: nixosMachine name) fleet.hosts;
  darwinConfigurations = lib.mapAttrs (name: _: darwinMachine name) fleet.darwinHosts;
}
