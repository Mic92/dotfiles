{ pkgs, self, ... }:
{
  # bunker-apply and bunker
  apps = self.inputs.secret-bunker-iroh.lib.secretsApps {
    inherit pkgs;
    modules = [
      ./.
      { _module.args.inputs = self.inputs; }
    ];
  };
}
