{ pkgs, self, ... }:
let
  inherit (self.inputs) secret-bunker-iroh;
  args = {
    inherit pkgs;
    modules = [
      ./.
      { _module.args.inputs = self.inputs; }
    ];
  };
  secrets = secret-bunker-iroh.lib.evalSecrets args;
in
{
  # bunker-apply and bunker
  apps = secret-bunker-iroh.lib.secretsApps args;

  # Read by the ship command, see pkgs/ship.
  packages = {
    bunker-cli = secret-bunker-iroh.packages.${pkgs.stdenv.hostPlatform.system}.secret-bunker-iroh;
    bunker-needs = pkgs.writeText "needs.json" (builtins.toJSON secrets.needs);
    # The secrets without their scripts. Unlike bunker-apply it evaluates
    # no package, which makes `ship secrets status` quick.
    bunker-outline = pkgs.writeText "secrets.json" (builtins.toJSON secrets.outline);
  };
}
