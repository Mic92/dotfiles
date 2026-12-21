# Authelia from the branch mic92 of github.com/Mic92/authelia: the master
# of upstream plus
#   - passkey registration without a rule that requires a second factor
#   - a first factor from the network identity of the client (tinc-auth)
{
  authelia,
  fetchFromGitHub,
  fetchPnpmDeps,
  pnpm_12,
}:
let
  version = "4.40.0-unstable-2026-12-20";

  src = fetchFromGitHub {
    owner = "Mic92";
    repo = "authelia";
    rev = "ebb16da62516cbd720564052024ba2fdfca02baa";
    hash = "sha256-TW7LGcQqSZyS4J0Q63cLh5mxW+BHs0kEkKV6QfeSTzQ=";
  };

  web = authelia.web.overrideAttrs (
    finalAttrs: _: {
      inherit src version;
      pnpmDeps = fetchPnpmDeps {
        inherit (finalAttrs)
          pname
          version
          src
          sourceRoot
          ;
        pnpm = pnpm_12;
        fetcherVersion = 4;
        hash = "sha256-PUK6c0bvFQ4+FVwqjLsgAGOGnDDPwUbxVq1CocVrd0U=";
      };
    }
  );
in
(authelia.override { authelia-web = web; }).overrideAttrs (old: {
  inherit src version;
  vendorHash = "sha256-npYOjc6PpQg2q3fca/dQWvPZkAw4Un41kZtcH8WVbJ8=";
  # The NixOS test of nixpkgs would become a check of this flake.
  passthru = removeAttrs old.passthru [ "tests" ];
})
