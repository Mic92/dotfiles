{
  pkgs,
  lib,
  inputs',
  self',
  self,
  ...
}:
let
  inputs = self.inputs;
  micsSkills = inputs'.mics-skills;
  aiTools = inputs'.llm-agents;
in
{
  packages = {
    forge-triage = inputs'.forge-triage.default;
    merge-when-green = pkgs.callPackage ./merge-when-green {
      flake-fmt = inputs'.flake-fmt.default;
    };
    claude-code = pkgs.callPackage ./claude-code {
      claude-code = inputs'.llm-agents.claude-code;
    };

    rbw = pkgs.callPackage ./rbw { };
    email-sync = pkgs.callPackage ./email-sync { inherit (self'.packages) rbw; };
    msmtp-with-sent = pkgs.callPackage ./msmtp-with-sent { };
    crabfit-cli = pkgs.python3.pkgs.callPackage ./crabfit-cli { };
    inherit (pkgs.callPackages ./firefox-extensions { })
      chrome-tab-gc-extension
      app-windows-extension
      ;
    # Stacked GitHub PRs from the command line
    maiao = pkgs.callPackage ./maiao { };
    # herdr plugin (fork with OSC 52 clipboard fallback)
    herdr-pluck = pkgs.callPackage ./herdr-pluck { };
    # herdr plugin: sesh-style workspace picker
    herdr-sesh = pkgs.callPackage ./herdr-sesh { };
    # herdr plugin: tmux-like automatic tab names
    herdr-autoname = pkgs.callPackage ./herdr-autoname { };
    # herdr plugin: sort tabs into per-project workspaces
    herdr-autospace = pkgs.callPackage ./herdr-autospace { };
    ghidra-cli = pkgs.callPackage ./ghidra-cli { };
    # Cross-platform secure pinentry (works on macOS and Linux)
    rbw-pinentry = pkgs.callPackage ./rbw_pinentry { };
    # Nix evaluation warnings extractor
    nix-eval-warnings = pkgs.callPackage ./nix-eval-warnings { };
    # Per-commit nixpkgs eval/build differ ("minihydra")
    minihydra = pkgs.callPackage ./minihydra { };
    # Reference all flake inputs to ensure they get cached
    flake-inputs = pkgs.callPackage ./flake-inputs { inherit inputs; };
    # Package updater CLI
    updater = pkgs.callPackage ./updater { };
    pi = aiTools.pi;
    # Sandboxed pi for calendar/email tasks
    pim = pkgs.callPackage ./pim {
      inherit (self'.packages)
        email-sync
        crabfit-cli
        msmtp-with-sent
        rbw
        ;
      pi = self'.packages.pi;
      calendar-cli = micsSkills.calendar-cli.override {
        msmtp = self'.packages.msmtp-with-sent;
      };
      db-cli = micsSkills.db-cli;
      kagi-search = micsSkills.kagi-search;
    };
    # Keeps the tinc host files in line with the secret bunker
    retiolum-hosts-sync = pkgs.callPackage ./retiolum-hosts-sync { };
    # Installs and deploys the machines of this repository
    ship = pkgs.callPackage ./ship {
      inherit (inputs'.secret-bunker-iroh) secret-bunker-iroh;
      iets = inputs'.iets.default;
    };
  }
  // lib.optionalAttrs pkgs.stdenv.hostPlatform.isDarwin {
    alertmanager-bar = pkgs.callPackage ./alertmanager-bar { };
    macprof = pkgs.callPackage ./macprof { };
    systemctl-macos = pkgs.callPackage ./systemctl { };
  }
  // lib.optionalAttrs (pkgs.stdenv.hostPlatform.system == "aarch64-darwin") {
    librewolf-macos = pkgs.callPackage ./librewolf-macos { };
    radicle-desktop = pkgs.callPackage ./radicle-desktop { };
  }
  // lib.optionalAttrs pkgs.stdenv.hostPlatform.isLinux {
    live-text = pkgs.python3.pkgs.callPackage ./live-text { };
    phantun = pkgs.callPackage ./phantun { };
    goatcounter = pkgs.callPackage ./goatcounter { };
    mallet = pkgs.callPackage ./mallet { };
    lisp-indent = pkgs.callPackage ./lisp-indent { };
    mastodon-hnbot = pkgs.python3.pkgs.callPackage ./mastodon-hnbot { };
    vaultwarden_ldap = pkgs.callPackage ./vaultwarden_ldap { };
  }
  // lib.optionalAttrs (pkgs.stdenv.hostPlatform.system == "x86_64-linux") {
    cewe-fotowelt = pkgs.callPackage ./cewe-fotowelt { };
    # Both live with the kitchen dashboard, the household's hub.
    voice-assistant = inputs'.missioncontrol.voice-assistant.override {
      inherit (self'.packages) voice-assistant-brain;
    };
    # va-check lints with mallet, which only this flake packages.
    voice-assistant-brain = inputs'.missioncontrol.voice-assistant-brain.override {
      inherit (self'.packages) mallet;
    };
  };
}
