{
  pkgs,
  config,
  lib,
  self,
  ...
}:
{
  imports = [
    ./modules/neovim
    ./modules/homeshick.nix
  ];

  nix.package = self.inputs.nix.packages.${pkgs.stdenv.hostPlatform.system}.nix;
  #nix.package = pkgs.nixVersions.latest;

  home.packages =
    with pkgs;
    [
      config.nix.package
      nixpkgs-review
      nix-prefetch
      mergiraf
      jujutsu
      # fork: file tree in the details view, until it lands upstream
      (jjui.overrideAttrs (old: {
        version = "${old.version}-tree";
        src = fetchFromGitHub {
          owner = "Mic92";
          repo = "jjui";
          rev = "55b4fe40f9269da5d04ff77643347fda77975147";
          hash = "sha256-hKyu+xvEyhRb3lCRlhhO0eqtuChNNdSsn8xw65bl9BM=";
        };
        vendorHash = "sha256-Hge8uWUMu4DTcvQJdIg7/P3qRJjEhLWowF1VOE3OR2c=";
      }))

      hexyl
      bc
      binutils
      ouch

      dust

      procs
      xcp

      socat
      htop
      hub
      tea
      gh
      hyperfine
      jq
      yq-go
      tig
      lazygit
      self.packages.${pkgs.stdenv.hostPlatform.system}.maiao
      git-absorb
      delta
      scc
      direnv
      nix-direnv
      fzf
      eza
      zoxide
      pinentry-curses
      fd
      bat
      moor
      vivid
      ripgrep
      ast-grep
      zsh
      less
      bashInteractive
      gnused
      gnugrep
      findutils
      ncurses
      glow
      (pkgs.runCommand "uutils-coreutils" { } ''
        mkdir -p $out/bin
        for i in ${pkgs.uutils-coreutils}/bin/*; do
          ln -s "$i" "$out/bin/$(basename "''${i#${pkgs.uutils-coreutils}/bin/uutils-}")"
        done
      '')
      git
      radare2
      ty

      self.packages.${pkgs.stdenv.hostPlatform.system}.forge-triage
      self.packages.${pkgs.stdenv.hostPlatform.system}.merge-when-green
      self.packages.${pkgs.stdenv.hostPlatform.system}.nix-eval-warnings
      self.inputs.direnv-instant.packages.${pkgs.stdenv.hostPlatform.system}.default
      self.inputs.flake-fmt.packages.${pkgs.stdenv.hostPlatform.system}.default
      self.inputs.nix-diff-rs.packages.${pkgs.stdenv.hostPlatform.system}.default
      self.inputs.nix-tree-rs.packages.${pkgs.stdenv.hostPlatform.system}.default
      # punch: CLI for punchcard.thalheim.io (start/stop timers, export timesheets)
      self.inputs.punchcard.packages.${pkgs.stdenv.hostPlatform.system}.punch
    ]
    ++ lib.optionals pkgs.stdenv.hostPlatform.isLinux [
      self.inputs.iets.packages.${pkgs.stdenv.hostPlatform.system}.default
      strace
      psmisc
      glibcLocales
      gdb
    ]
    ++ lib.optionals pkgs.stdenv.hostPlatform.isDarwin [ iproute2mac ];

  home.enableNixpkgsReleaseCheck = false;

  # better eval time
  manual.html.enable = false;
  manual.manpages.enable = false;
  manual.json.enable = false;

  home.stateVersion = "23.11";
  home.username = lib.mkDefault "joerg";
  home.homeDirectory =
    if pkgs.stdenv.hostPlatform.isDarwin then
      "/Users/${config.home.username}"
    else
      "/home/${config.home.username}";
  programs.home-manager.enable = true;
}
