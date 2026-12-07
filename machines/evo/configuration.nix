{
  self,
  lib,
  pkgs,
  config,
  ...
}:
{
  system.primaryUser = "joerg";

  # Manual build breaks when nixpkgs is newer than nix-darwin (removed
  # nixos-render-docs flags); we don't need docs on this machine anyway.
  documentation.enable = false;

  networking.hostName = "evo";
  nixpkgs.hostPlatform = "aarch64-darwin";

  imports = [
    self.inputs.srvos.darwinModules.common
    self.inputs.srvos.darwinModules.mixins-telegraf
    self.inputs.srvos.darwinModules.mixins-terminfo
    self.inputs.srvos.darwinModules.mixins-nix-experimental
    ../../darwinModules/bunker.nix
    ../../darwinModules/app-store
    ../../darwinModules/nix-casks.nix
    ../../darwinModules/nix-daemon.nix
    ../../darwinModules/nix-index.nix
    ../../nixosModules/nix-grpc-cert.nix
    ../../darwinModules/openssh.nix
    ../../darwinModules/remote-builder.nix
    ../../darwinModules/sudo.nix
    self.inputs.kartei.darwinModules.retiolum
    self.inputs.kartei.darwinModules.ca
    ../../darwinModules/retiolum.nix
    ../../nixosModules/tum-vpn
  ];

  system.activationScripts.postActivation.text = ''
    # disable spotlight
    launchctl unload -w /System/Library/LaunchDaemons/com.apple.metadata.mds.plist >/dev/null 2>&1 || true
    # disable fseventsd on /nix volume
    mkdir -p /nix/.fseventsd
    test -e /nix/.fseventsd/no_log || touch /nix/.fseventsd/no_log
    # hide /nix from Finder + Spotlight: Finder caches a TFSInfo/_FileCache node
    # per /nix/store entry (~700k objects, ~1GB RSS) when it enumerates the dir
    test -e /nix/.metadata_never_index || touch /nix/.metadata_never_index
    chflags hidden /nix

    # Disable AirPlay Receiver to prevent FUSkyBridge from holding locks
    # in WindowServer, which can cause watchdog timeout crashes.
    sudo -u joerg defaults -currentHost write com.apple.controlcenter AirplayReceiverEnabled -bool false
  '';

  fonts.packages = [ pkgs.nerd-fonts.fira-code ];

  # clan still declares the secrets that it finds in sops/ for this
  # machine. Nothing reads them anymore.
  sops.secrets = lib.mkForce { };

  # fix vim repeat key
  system.defaults.NSGlobalDomain.ApplePressAndHoldEnabled = false;
  # Show hidden files so Finder can browse / and /tmp like Linux
  system.defaults.finder.AppleShowAllFiles = true;

  users.users.joerg.home = "/Users/joerg";

  environment.etc."nix-darwin".source = "${config.users.users.joerg.home}/.homesick/repos/dotfiles";

  environment.systemPackages = [
    pkgs.python3
    pkgs.nixos-rebuild
    pkgs.pinentry_mac
    self.packages.${pkgs.stdenv.hostPlatform.system}.systemctl-macos
    self.packages.${pkgs.stdenv.hostPlatform.system}.rbw-pinentry
  ];

  programs.zsh.enable = true;

  system.stateVersion = 5;

  srvos.flake = self;
}
