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
  # bunker-apply and bunker
  apps = secret-bunker-iroh.lib.secretsApps args;
in
{
  inherit apps;

  # Read by the ship command, see pkgs/ship.
  packages = {
    # Both apps behind one build, so that ship evaluates the flake once
    # and then runs them as often as it needs.
    bunker-apps = pkgs.linkFarm "bunker-apps" (
      pkgs.lib.mapAttrs' (name: app: pkgs.lib.nameValuePair "bin/${name}" app.program) apps
    );
    bunker-cli = secret-bunker-iroh.packages.${pkgs.stdenv.hostPlatform.system}.secret-bunker-iroh;
    bunker-needs = pkgs.writeText "needs.json" (builtins.toJSON secrets.needs);
    # The secrets without their scripts. Unlike bunker-apply it evaluates
    # no package, which makes `ship secrets status` quick.
    bunker-outline = pkgs.writeText "secrets.json" (builtins.toJSON secrets.outline);
  };
}
