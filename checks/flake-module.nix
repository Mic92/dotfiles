{
  lib,
  self',
  self,
  system,
  ...
}:
let
  machinesPerSystem = {
    aarch64-linux = [
      "eva"
    ];
    x86_64-linux = [
      "blob64"
      "eve"
      "turingmachine"
      "matchbox"
      "falks-laptop"
      "jacquardmachine"
      "dorits-laptop"
    ];
  };
  darwinMachinesPerSystem = {
    aarch64-darwin = [
      "evo"
    ];
  };
  nixosMachines = lib.mapAttrs' (n: lib.nameValuePair "nixos-${n}") (
    lib.genAttrs (machinesPerSystem.${system} or [ ]) (
      name: self.nixosConfigurations.${name}.config.system.build.toplevel
    )
  );
  darwinMachines = lib.mapAttrs' (n: lib.nameValuePair "darwin-${n}") (
    lib.genAttrs (darwinMachinesPerSystem.${system} or [ ]) (
      name: self.darwinConfigurations.${name}.system
    )
  );

  blacklistPackages = [
    "install-iso"
    "nspawn-template"
    "netboot-pixie-core"
    "netboot"
  ];
  packages = lib.mapAttrs' (n: lib.nameValuePair "package-${n}") (
    lib.filterAttrs (n: _v: !(builtins.elem n blacklistPackages)) self'.packages
  );
  devShells = lib.mapAttrs' (n: lib.nameValuePair "devShell-${n}") self'.devShells;
  packageTests = lib.concatMapAttrs (
    pname: pkg:
    lib.mapAttrs' (tname: lib.nameValuePair "package-${pname}-test-${tname}") (pkg.tests or { })
  ) self'.packages;
  homeConfigurations = lib.mapAttrs' (
    name: config: lib.nameValuePair "home-manager-${name}" config.activation-script
  ) (self'.legacyPackages.homeConfigurations or { });
in
{
  # Warning for testing eval warning reporting in CI
  checks = (
    nixosMachines // darwinMachines // packages // packageTests // devShells // homeConfigurations
  );
}
