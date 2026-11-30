{
  lib,
  stdenv,
  symlinkJoin,
  sbcl,
  socat,
  git,
  mallet,
  tzdata,
  writeShellApplication,
  makeWrapper,
  curl,
  mpv,
  numbat,
  playerctl,
  libnotify,
  android-tools,
  fetchurl,
}:
let
  # Not ours to redistribute, so it is fetched rather than checked in.
  shutdownSound = fetchurl {
    url = "https://archive.org/download/windows_xp_shutdown_sound/windows_xp_shutdown.ogg";
    hash = "sha256-xHLmc13wigIWunBv6y64tdNhA47t9ZKR2fpD37io5Pw=";
  };
  lisp = sbcl.withPackages (p: [
    p.coalton
    p.alexandria
    p.trivia
    p.com_dot_inuoe_dot_jzon
    p.parachute
    p.cl-ppcre
  ]);
  src = lib.fileset.toSource {
    # The golden file is shared with the Rust side.
    root = ../.;
    fileset = lib.fileset.unions [
      ../tests/golden.tsv
      ../tests/protocol
      ./voice-assistant-brain.asd
      ./src
      ./skills
      ./tests
      ./build.lisp
      ./check.lisp
      ./strict.lisp
      ./deps.lisp
      ./dev.lisp
    ];
  };
  brain = stdenv.mkDerivation {
    pname = "voice-assistant-brain";
    version = "0.1.0";
    inherit src;
    nativeBuildInputs = [
      lisp
      makeWrapper
    ];
    # ASDF writes fasls to the cache dir.
    buildPhase = ''
      export HOME=$TMPDIR XDG_CACHE_HOME=$TMPDIR/cache TZDIR=${tzdata}/share/zoneinfo
      cd brain
      sbcl --noinform --non-interactive --load check.lisp
      sbcl --noinform --non-interactive --load build.lisp va-brain
      sbcl --noinform --non-interactive --load deps.lisp deps.core
    '';
    installPhase = ''
      install -Dm755 va-brain $out/bin/va-brain
      # web lookups, the radio, players, notifications and the TV. noctalia,
      # systemctl and friends come from the session's PATH.
      wrapProgram $out/bin/va-brain --set-default VA_SHUTDOWN_SOUND ${shutdownSound} --prefix PATH : ${
        lib.makeBinPath [
          curl
          mpv
          numbat
          playerctl
          libnotify
          android-tools
        ]
      }
      install -Dm644 deps.core $out/lib/va-brain/deps.core
      install -Dm644 dev.lisp $out/lib/va-brain/dev.lisp
    '';
    # The executable carries its own runtime and core.
    dontStrip = true;
  };
  sock = name: ''"''${XDG_RUNTIME_DIR:-/tmp}/voice-assistant/${name}.sock"'';
  va-eval = writeShellApplication {
    name = "va-eval";
    runtimeInputs = [ socat ];
    text = ''
      sock=${sock "dev"}
      if [ "''${1:-}" = --live ]; then
        sock=${sock "eval"}
        shift
      fi
      if [ "$#" -eq 0 ]; then
        echo "usage: va-eval [--live] FORM..." >&2
        exit 2
      fi
      printf '%s\n' "$*" | socat -t 60 - "UNIX-CONNECT:$sock"
    '';
  };
  va-check = writeShellApplication {
    name = "va-check";
    runtimeInputs = [
      va-eval
      mallet
      git
    ];
    text = ''
      cd "''${VA_BRAIN_SRC:-$(git rev-parse --show-toplevel)/pkgs/voice-assistant/brain}"
      status=0
      mallet src skills tests ./*.lisp ./*.asd || status=1
      va-eval '(va:check)' | tee /dev/stderr | tail -1 | grep -q '^T$' || status=1
      exit "$status"
    '';
  };
  va-reload = writeShellApplication {
    name = "va-reload";
    runtimeInputs = [
      socat
      git
    ];
    text = ''
      src=''${VA_BRAIN_SRC:-$(git rev-parse --show-toplevel)/pkgs/voice-assistant/brain}
      printf '(va:reload "%s")\n' "$src" | socat -t 600 - "UNIX-CONNECT:"${sock "eval"}
    '';
  };
  va-dev = writeShellApplication {
    name = "va-dev";
    runtimeInputs = [
      lisp
      git
    ];
    text = ''
      VA_BRAIN_SRC=''${VA_BRAIN_SRC:-$(git rev-parse --show-toplevel)/pkgs/voice-assistant/brain}
      export VA_BRAIN_SRC
      exec sbcl --core ${brain}/lib/va-brain/deps.core --noinform \
        --disable-debugger --load ${brain}/lib/va-brain/dev.lisp
    '';
  };
in
symlinkJoin {
  name = "voice-assistant-brain-0.1.0";
  paths = [
    brain
    va-eval
    va-check
    va-dev
    va-reload
  ];
}
