{
  lib,
  buildGoModule,
  makeWrapper,
  golangci-lint,
  gnutar,
  nixos-anywhere,
  nixos-rebuild-ng,
  openssh,
  secret-bunker-iroh,
}:
buildGoModule {
  pname = "ship";
  version = "0-unstable";
  src = lib.fileset.toSource {
    root = ./.;
    fileset = lib.fileset.unions [
      ./go.mod
      ./go.sum
      ./.golangci.yml
      (lib.fileset.fileFilter (file: file.hasExt "go") ./.)
    ];
  };
  vendorHash = "sha256-j7bdPm8GjZb6Jgxl6z8L29H8LBRmzpoih2BpyrCKXT0=";

  env.CGO_ENABLED = 0;

  nativeBuildInputs = [ makeWrapper ];
  nativeCheckInputs = [ golangci-lint ];
  preCheck = ''
    HOME=$TMPDIR golangci-lint run
  '';
  # nix is taken from the environment, so that it is the one that the
  # user has configured.
  postInstall = ''
    wrapProgram $out/bin/ship --prefix PATH : ${
      lib.makeBinPath [
        gnutar
        nixos-anywhere
        nixos-rebuild-ng
        openssh
        secret-bunker-iroh
      ]
    }
  '';

  meta = {
    description = "Install and update the machines of this repository";
    mainProgram = "ship";
    platforms = lib.platforms.unix;
  };
}
