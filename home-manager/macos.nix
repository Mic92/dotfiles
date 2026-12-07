{
  self,
  pkgs,
  inputs,
  ...
}:
{
  imports = [
    ./modules/alertmanager-bar.nix
    ./modules/calendar.nix
    ./modules/ai.nix
    ./modules/mail.nix
    ./modules/atuin-autosync.nix
  ];
  home.packages = [
    self.packages.${pkgs.stdenv.hostPlatform.system}.rbw
    pkgs.radicle-node
    inputs.strace-macos.packages.${pkgs.stdenv.hostPlatform.system}.default
    inputs.niks3.packages.${pkgs.stdenv.hostPlatform.system}.niks3
  ];
}
