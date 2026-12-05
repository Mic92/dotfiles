{
  config,
  lib,
  self,
  ...
}:
let
  # The grpc:// plugin dispatcher only ships builds for released Nix
  # versions. On pre-release Nix (from the `nix` flake input) it bails out
  # with "no plugin build for Nix ...", so keep grpc disabled there for now.
  grpcSupported = !lib.hasInfix "pre" config.nix.package.version;
in
{
  # grpc:// store plugin so nix can reach eve's gRPC nix-daemon. The
  # dispatcher loads the plugin matching the running Nix version and is safe
  # to load globally via nix.conf. The flake only ships a NixOS module, but
  # client.nix only touches nix.settings, which nix-darwin provides too.
  imports = [ "${self.inputs.nix-grpc-store}/nixos/client.nix" ];
  programs.nix-grpc-store.enable = grpcSupported;

  nix.distributedBuilds = true;

  services.bunker-creds.files.ssh-remote-builder.credential = "ssh-key@remote-builder";

  nix.buildMachines = lib.optionals grpcSupported [
    {
      # gRPC nix-daemon on eve. client cert via `nix-grpc-cert`.
      hostName = "grpc://eve.thalheim.io:50051";
      protocol = null;
      systems = [
        "x86_64-linux"
        "i686-linux"
        "aarch64-linux"
      ];
      maxJobs = 64;
      supportedFeatures = [
        "big-parallel"
        "kvm"
        "nixos-test"
        "recursive-nix"
        "uid-range"
      ];
    }
  ];

  programs.ssh.extraConfig = ''
    Host irene
      User nix
      ProxyJump login-tum
      HostName irene.dos.cit.tum.de
      IdentityFile ${config.services.bunker-creds.files.ssh-remote-builder.path}
    Host jamie
      User nix
      ProxyJump login-tum
      HostName jamie.dos.cit.tum.de
      IdentityFile ${config.services.bunker-creds.files.ssh-remote-builder.path}
    Host eliza
      User nix
      ProxyJump login-tum
      HostName eliza.dos.cit.tum.de
      IdentityFile ${config.services.bunker-creds.files.ssh-remote-builder.path}
    Host login-tum
      User tunnel
      HostName login.dse.in.tum.de
      IdentityFile ${config.services.bunker-creds.files.ssh-remote-builder.path}
  '';
}
