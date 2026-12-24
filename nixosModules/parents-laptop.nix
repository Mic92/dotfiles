# What the laptops of my parents have in common.
{ pkgs, self, ... }:
{
  imports = [
    ./kde
    ./packages.nix
    ./powertop.nix
    ./fluent-bit.nix
    ./users.nix
    ./tracing.nix
    ./pipewire.nix
    ./fhs-compat.nix
    ./rustdesk-client.nix
    ./firefox.nix
    ./matchbox-share.nix

    self.nixosModules.default
    self.inputs.home-manager.nixosModules.home-manager
    self.inputs.srvos.nixosModules.desktop
  ];

  nixpkgs.pkgs = self.inputs.nixpkgs.legacyPackages.x86_64-linux;

  boot.plymouth.enable = true;
  services.fwupd.enable = true;

  i18n.defaultLocale = "de_DE.UTF-8";

  # Mozilla programs do not follow the locale of the system on their own.
  programs.firefox = {
    languagePacks = [ "de" ];
    policies.RequestedLocales = [ "de" ];
  };
  programs.thunderbird = {
    languagePacks = [ "de" ];
    policies.RequestedLocales = [ "de" ];
  };

  # Where Firefox and Thunderbird look for dictionaries to check the spelling.
  environment.sessionVariables.DICPATH = "/run/current-system/sw/share/hunspell";

  networking.networkmanager.enable = true;
  time.timeZone = null;
  services.geoclue2.enable = true;

  hardware = {
    graphics.enable = true;
    graphics.enable32Bit = true;
    bluetooth.enable = true;
  };

  environment.systemPackages = with pkgs; [
    celluloid
    mpv
    inkscape
    ubuntu-classic
    aspell
    aspellDicts.de
    aspellDicts.fr
    aspellDicts.en
    hunspell
    hunspellDicts.de_DE
    hunspellDicts.en-gb-ise
    gimp
    wl-clipboard
    poppler-utils
    libreoffice
  ];

  fonts.enableDefaultPackages = true;

  documentation.doc.enable = false;
  documentation.man.enable = false;

  services.openssh.enable = true;
  services.printing = {
    enable = true;
    browsing = true;
    drivers = [ pkgs.gutenprint ];
  };
}
