{
  description = "NixOS configuration with flakes";

  nixConfig.extra-substituters = [ "https://cache.thalheim.io" ];
  nixConfig.extra-trusted-public-keys = [
    "cache.thalheim.io-1:R7msbosLEZKrxk/lKxf9BTjOOH7Ax3H0Qj0/6wiHOgc="
  ];

  # To update all inputs:
  # $ nix flake update
  inputs = {
    adios-flake.url = "github:Mic92/adios-flake";

    # Kept as a top-level input so upstream dependencies that use
    # flake-parts all share a single copy via follows.
    flake-parts.url = "github:hercules-ci/flake-parts";
    flake-parts.inputs.nixpkgs-lib.follows = "nixpkgs";

    hercules-ci-effects.url = "git+https://github.com/hercules-ci/hercules-ci-effects?shallow=1";
    hercules-ci-effects.inputs.nixpkgs.follows = "nixpkgs";
    hercules-ci-effects.inputs.flake-parts.follows = "flake-parts";

    harmonia.url = "github:nix-community/harmonia";
    harmonia.inputs.nixpkgs.follows = "nixpkgs";
    harmonia.inputs.crane.follows = "crane";
    harmonia.inputs.nix-darwin.follows = "nix-darwin";
    harmonia.inputs.nix.follows = "nix";

    nix-index-database.url = "github:nix-community/nix-index-database";
    nix-index-database.inputs.nixpkgs.follows = "nixpkgs";

    nix-tarmac.url = "github:Mic92/nix-tarmac";
    nix-tarmac.inputs.nixpkgs.follows = "nixpkgs";

    noctalia-plugins.url = "github:Mic92/noctalia-plugins";
    noctalia-plugins.inputs.nixpkgs.follows = "nixpkgs";

    # nix-1 main carries the tribuchet external-builders uid-range patch
    nix.url = "git+https://github.com/Mic92/nix-1?shallow=1";
    nix.inputs.nixpkgs.follows = "nixpkgs";
    nix.inputs.flake-compat.follows = "";
    nix.inputs.nixpkgs-regression.follows = "";
    nix.inputs.git-hooks-nix.follows = "";
    nix.inputs.nixpkgs-23-11.follows = "";
    nix.inputs.flake-parts.follows = "flake-parts";

    nixpkgs.url = "git+https://github.com/Mic92/nixpkgs?shallow=1&ref=main";
    # for development
    #nixpkgs.url = "/home/joerg/git/nixpkgs";
    # for development
    sops-nix.url = "github:Mic92/sops-nix";
    sops-nix.inputs.nixpkgs.follows = "nixpkgs";

    kartei.url = "github:krebs/kartei";
    kartei.inputs.nixpkgs.follows = "nixpkgs";
    kartei.inputs.tincr.follows = "tincr";
    kartei.inputs.crane.follows = "crane";
    kartei.inputs.fenix.follows = "fenix";
    kartei.inputs.treefmt-nix.follows = "treefmt-nix";

    fenix.url = "github:nix-community/fenix";
    fenix.inputs.nixpkgs.follows = "nixpkgs";
    fenix.inputs.rust-analyzer-src.follows = "";

    tincr.url = "github:Mic92/tincr";
    tincr.inputs.nixpkgs.follows = "nixpkgs";
    tincr.inputs.treefmt-nix.follows = "treefmt-nix";
    tincr.inputs.crane.follows = "crane";
    tincr.inputs.fenix.follows = "fenix";

    tribuchet.url = "github:Mic92/tribuchet";
    tribuchet.inputs.nixpkgs.follows = "nixpkgs";
    tribuchet.inputs.nix-darwin.follows = "nix-darwin";
    tribuchet.inputs.crane.follows = "crane";
    tribuchet.inputs.treefmt-nix.follows = "treefmt-nix";

    #spora.url = "github:krebs/spora";
    #spora.inputs.nixpkgs.follows = "nixpkgs";

    nixos-hardware.url = "github:NixOS/nixos-hardware";
    nixos-hardware.inputs.nixpkgs.follows = "nixpkgs";

    systems.url = "github:nix-systems/default";

    nix-grpc-store.url = "github:Mic92/nix-grpc-store";
    nix-grpc-store.inputs.nixpkgs.follows = "nixpkgs";
    nix-grpc-store.inputs.niks3.follows = "niks3";

    flakelet.url = "github:Mic92/flakelet";
    flakelet.inputs.nixpkgs.follows = "nixpkgs";
    flakelet.inputs.adios.follows = "adios-flake/adios";
    flakelet-relay.url = "github:Mic92/flakelet-relay";
    flakelet-relay.inputs.nixpkgs.follows = "nixpkgs";
    flakelet-relay.inputs.flakelet.follows = "flakelet";
    flakelet-relay.inputs.crane.follows = "crane";
    flakelet-relay.inputs.treefmt-nix.follows = "treefmt-nix";
    flakelet-nginx.url = "github:Mic92/flakelet-nginx";
    flakelet-postgres.url = "github:Mic92/flakelet-postgres";

    nixbot.url = "git+https://github.com/Mic92/nixbot?shallow=1&ref=main";
    nixbot.inputs.nixpkgs.follows = "nixpkgs";
    nixbot.inputs.treefmt-nix.follows = "treefmt-nix";

    tangled.url = "git+https://tangled.org/tangled.org/core?shallow=1";
    tangled.inputs.nixpkgs.follows = "nixpkgs";
    tangled.inputs.nixpkgs-pds.follows = "nixpkgs";
    tangled.inputs.fenix.follows = "fenix";
    # Only knot-rs is used; the stubbed inputs feed tangled's other packages.
    tangled.inputs.microvm.follows = "";
    tangled.inputs.flake-compat.follows = "";
    tangled.inputs.hydrant.follows = "";
    tangled.inputs.hydrant-dev.follows = "";
    tangled.inputs.indigo.follows = "";
    tangled.inputs.timeless-fonts-src.follows = "";
    tangled.inputs.ibm-plex-mono-src.follows = "";
    tangled.inputs.sqlite-lib-src.follows = "";
    tangled.inputs.gomod2nix.follows = "";

    # Fork carrying TACK_BUILDKITE_API_URL until it is upstream.
    tack.url = "github:Mic92/tack/buildkite-api-url";
    tack.inputs.nixpkgs.follows = "nixpkgs";
    tack.inputs.flake-utils.follows = "flake-utils";

    home-manager.url = "github:nix-community/home-manager";
    home-manager.inputs.nixpkgs.follows = "nixpkgs";

    flake-registry.url = "github:NixOS/flake-registry";
    flake-registry.flake = false;

    nix-darwin.url = "github:nix-darwin/nix-darwin";
    nix-darwin.inputs.nixpkgs.follows = "nixpkgs";

    strace-macos.url = "github:Mic92/strace-macos";
    strace-macos.inputs.nixpkgs.follows = "nixpkgs";
    strace-macos.inputs.treefmt-nix.follows = "treefmt-nix";
    strace-macos.inputs.flake-parts.follows = "flake-parts";

    iets.url = "github:numtide/iets";
    iets.inputs.nixpkgs.follows = "nixpkgs";
    iets.inputs.crane.follows = "crane";

    forge-triage.url = "github:Mic92/forge-triage";
    forge-triage.inputs.nixpkgs.follows = "nixpkgs";

    # TODO: switch back to pinpox/punchcard once
    # https://github.com/pinpox/punchcard/pull/9 is merged
    punchcard.url = "github:Mic92/punchcard/lazy-oidc";
    punchcard.inputs.nixpkgs.follows = "nixpkgs";

    herdr-eternal.url = "github:Mic92/herdr-eternal";
    herdr-eternal.inputs.nixpkgs.follows = "nixpkgs";
    herdr-eternal.inputs.treefmt-nix.follows = "treefmt-nix";
    herdr-eternal.inputs.crane.follows = "crane";
    # Only needed for herdr-eternal's own integration tests.
    herdr-eternal.inputs.herdr.follows = "";

    radicle-mirror.url = "github:Mic92/radicle-mirror";
    radicle-mirror.inputs.nixpkgs.follows = "nixpkgs";
    radicle-mirror.inputs.treefmt-nix.follows = "treefmt-nix";

    gitea-mq.url = "github:Mic92/gitea-mq";
    gitea-mq.inputs.nixpkgs.follows = "nixpkgs";
    gitea-mq.inputs.treefmt-nix.follows = "treefmt-nix";

    srvos.url = "github:nix-community/srvos";
    srvos.inputs.nixpkgs.follows = "nixpkgs";

    clan-core.url = "git+https://git.clan.lol/clan/clan-core?ref=main";
    #clan-core.url = "path:///Users/joerg/git/clan-core";
    #clan-core.url = "git+https://git.clan.lol/clan/clan-core?ref=nixos-rebuild";
    #clan-core.url = "git+file:///home/joerg/work/clan/clan-core";
    clan-core.inputs.nixpkgs.follows = "nixpkgs";
    clan-core.inputs.sops-nix.follows = "sops-nix";
    clan-core.inputs.treefmt-nix.follows = "treefmt-nix";
    clan-core.inputs.disko.follows = "disko";
    clan-core.inputs.flake-parts.follows = "flake-parts";
    clan-core.inputs.systems.follows = "systems";
    clan-core.inputs.nix-darwin.follows = "nix-darwin";

    disko.url = "github:nix-community/disko";
    disko.inputs.nixpkgs.follows = "nixpkgs";

    direnv-instant.url = "github:Mic92/direnv-instant";
    direnv-instant.inputs.nixpkgs.follows = "nixpkgs";
    direnv-instant.inputs.treefmt-nix.follows = "treefmt-nix";
    direnv-instant.inputs.flake-parts.follows = "flake-parts";

    treefmt-nix.url = "github:numtide/treefmt-nix";
    treefmt-nix.inputs.nixpkgs.follows = "nixpkgs";

    flake-fmt.url = "github:Mic92/flake-fmt";
    flake-fmt.inputs.nixpkgs.follows = "nixpkgs";

    flake-utils.url = "github:numtide/flake-utils";
    flake-utils.inputs.systems.follows = "systems";

    crane.url = "github:ipetkov/crane";

    secret-bunker-iroh.url = "github:Mic92/secret-bunker-iroh/systemd";
    secret-bunker-iroh.inputs.nixpkgs.follows = "nixpkgs";
    secret-bunker-iroh.inputs.crane.follows = "crane";
    secret-bunker-iroh.inputs.systems.follows = "systems";

    llm-agents = {
      url = "github:numtide/llm-agents.nix";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.flake-parts.follows = "flake-parts";
      inputs.systems.follows = "systems";
    };

    nix-diff-rs = {
      url = "github:Mic92/nix-diff-rs";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.treefmt-nix.follows = "treefmt-nix";
      inputs.flake-parts.follows = "flake-parts";
    };

    nix-tree-rs = {
      url = "github:Mic92/nix-tree-rs";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.treefmt-nix.follows = "treefmt-nix";
      inputs.flake-parts.follows = "flake-parts";
    };

    nix-casks = {
      url = "github:atahanyorganci/nix-casks/archive";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.treefmt-nix.follows = "treefmt-nix";
      inputs.flake-parts.follows = "flake-parts";
    };

    niks3 = {
      url = "github:Mic92/niks3";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.treefmt-nix.follows = "treefmt-nix";
    };

    freelancer-toolbox.url = "github:numtide/freelancer-toolbox";
    freelancer-toolbox.inputs.nixpkgs.follows = "nixpkgs";
    freelancer-toolbox.inputs.treefmt-nix.follows = "treefmt-nix";

    mics-skills = {
      url = "github:Mic92/mics-skills";
      inputs.nixpkgs.follows = "nixpkgs";
      inputs.treefmt-nix.follows = "treefmt-nix";
    };

    #microvm.url = "github:astro/microvm.nix";
    #microvm.inputs.nixpkgs.follows = "nixpkgs";
    #microvm.inputs.flake-utils.follows = "flake-utils";
  };

  outputs =
    inputs@{ adios-flake, self, ... }:
    adios-flake.lib.mkFlake {
      inherit inputs self;
      systems = [
        "x86_64-linux"
        "aarch64-linux"
        "aarch64-darwin"
      ];
      modules = [
        ./home-manager/flake-module.nix
        ./home-manager/modules/neovim/flake-module.nix
        ./devshell/flake-module.nix
        ./pkgs/flake-module.nix
        ./openwrt/flake-module.nix
        ./checks/flake-module.nix
        ./bunker/flake-module.nix
      ];
      flake =
        let
          # Evaluate clan outside mkFlake since it produces system-agnostic outputs
          clan = import ./machines/inventory.nix self;
        in
        {
          inherit (clan.config)
            nixosConfigurations
            darwinConfigurations
            darwinModules
            clanInternals
            ;

          clan = clan.config;

          nixosModules.default = ./nixosModules/default.nix;
          nixosModules.authelia = ./nixosModules/authelia;

          herculesCI = import ./checks/effects.nix { inherit inputs self; };
        };
    };
}
