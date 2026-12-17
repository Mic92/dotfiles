{
  config,
  pkgs,
  self,
  lib,
  ...
}:
let
  inherit (self.inputs) tribuchet;
  restartUnits = [ "flakelet-tribuchet-hub" ];
in
{
  imports = [ tribuchet.nixosModules.default ];

  # The hub reads <configDir>/ca/{hub.crt,hub.key,ca.crt}. The secret bunker
  # generates them, see machines/eve/certificates.nix.
  services.bunker-creds.files = {
    tribuchet-ca = {
      credentials = [ "ca.crt@tribuchet" ];
      path = "/etc/tribuchet/ca/ca.crt";
      inherit restartUnits;
    };
    tribuchet-hub-crt = {
      credentials = [ "ca.hub-crt@tribuchet" ];
      path = "/etc/tribuchet/ca/hub.crt";
      inherit restartUnits;
    };
    tribuchet-hub-key = {
      credentials = [ "ca.hub-key@tribuchet" ];
      path = "/etc/tribuchet/ca/hub.key";
      inherit restartUnits;
    };
  };

  # lassulus fetches his worker certificates from here, see
  # machines/eve/certificates.nix.
  ship.publicFiles = {
    "tribuchet-atlas@public" = ./tribuchet/lassulus/atlas.crt;
    "tribuchet-hephaestus@public" = ./tribuchet/lassulus/hephaestus.crt;
  };

  services.flakelets.services.tribuchet-hub = {
    flake = "github:Mic92/tribuchet";
    output = "flakelets.hub";
    autoUpdate.enable = true;
    settings = {
      nixConfigPath = toString config.services.tribuchet-hub.externalBuilders.nixConfigPath;
      hub.metrics-listen = "127.0.0.1:7438";
    };
  };

  services.tribuchet-hub = {
    openFirewall = true;
    externalBuilders = {
      enable = true;
      # the flakelet's RuntimeDirectory
      nixConfigPath = "/run/tribuchet-hub/nix.conf";
      # The hub derives external-builders and max-jobs from the workers
      # actually connected (eliza aarch64-linux, jamie x86_64-linux, and
      # whatever else joins), so we do not hard-code a systems list. A
      # declined build (no worker up) still falls back to a local build.
      dynamic = true;
      # nix-1 main already carries the uid-range patch (see flake input).
      patchNix = false;
      nixPackage = self.inputs.nix.packages.${pkgs.stdenv.hostPlatform.system}.nix;
    };
  };

  # An external build burns no local CPU (it relays to a worker), but it
  # still reserves a build slot AND an auto-allocated uid slot on eve
  # while it runs. max-jobs is raised well past eve's core count by the
  # hub (oversubscribed to keep every worker fed), so the uid pool must
  # not become the hidden ceiling: auto-allocate-uids hands out
  # id-count / 65536 slots, so size id-count to cover the hub's
  # max-jobs-cap (default 256 -> 256 * 65536).
  nix.settings.id-count = 256 * 65536;

  # nix-daemon.nix already sets nix.package; the externalBuilders option
  # sets it again, so force the single patched nix-1 definition.
  nix.package = lib.mkForce self.inputs.nix.packages.${pkgs.stdenv.hostPlatform.system}.nix;
}
