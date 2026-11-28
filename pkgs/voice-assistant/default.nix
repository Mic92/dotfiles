{
  lib,
  stdenv,
  rustPlatform,
  fetchFromGitHub,
  fetchurl,
  fetchzip,
  linkFarm,
  autoPatchelfHook,
  makeWrapper,
  pkg-config,
  pipewire,
  onnxruntime,
  libnotify,
  playerctl,
  espeak-ng,
  voice-assistant-brain,
  # one of uisfx's sets: arcade cinematic dreamy glass mechanical minimal
  # organic rubber scifi soft studio zen
  soundTheme ? "mechanical",
}:
let
  # TFLite micro frontend + kissfft, as used by microWakeWord
  microFeatures = fetchFromGitHub {
    owner = "rhasspy";
    repo = "pymicro-features";
    tag = "v2.0.2";
    hash = "sha256-bCvrsvifUxM7jfqBePmcYviZ5pIy1ZApq48Pu/5b7AM=";
  };
  # prebuilt libtensorflowlite_c and the official wake word models
  microWakeWord = fetchFromGitHub {
    owner = "OHF-Voice";
    repo = "pymicro-wakeword";
    tag = "v2.5.0";
    hash = "sha256-hyCH0yMUyQbAER+kvIgdlMDSbH4RVq7tFaxSprqCdRw=";
  };
  tfliteLibDir = "${microWakeWord}/lib/${
    {
      x86_64-linux = "linux_amd64";
      aarch64-linux = "linux_arm64";
    }
    .${stdenv.hostPlatform.system}
  }";
  vadModel = fetchurl {
    url = "https://raw.githubusercontent.com/snakers4/silero-vad/v5.1.2/src/silero_vad/data/silero_vad.onnx";
    hash = "sha256-JiOilT9v89LB5hdAxs23FoEzR5smff7xFKSjzFvdeI8=";
  };
  # NVIDIA parakeet-unified-en-0.6b (NVIDIA Open Model License), int8 RNNT
  asrModel = fetchzip {
    url = "https://github.com/k2-fsa/sherpa-onnx/releases/download/asr-models/sherpa-onnx-nemo-parakeet-unified-en-0.6b-int8-non-streaming.tar.bz2";
    hash = "sha256-2cG9a95labt6PBn6utz/mtHUlfpp18nJ3Bv95g/lwP4=";
  };
  intentModel =
    let
      hf =
        f: "https://huggingface.co/Xenova/gte-small/resolve/5927d1727bb12db490052a1b33265ad78058de08/${f}";
    in
    linkFarm "gte-small" {
      "model.onnx" = fetchurl {
        url = hf "onnx/model_quantized.onnx";
        hash = "sha256-GN7BBRCbYAQ2l5nKR2H7j7QTxkFywCFHvPrBhrXF9ss=";
      };
      "vocab.txt" = fetchurl {
        url = hf "vocab.txt";
        hash = "sha256-B+ztN1zsFE0nyQAkHz4zlHjeyVj5L928VR8pXJkgOKM=";
      };
    };
  # Kitten TTS 2 mini (Apache-2.0): the int8 model, its English voices and
  # the CMUdict and BART that say what misaki's lexicon lacks
  ttsModel =
    let
      hf =
        f:
        "https://huggingface.co/KittenML/kitten-tts-2-mini/resolve/8e89ae2a718ee4bb893c67d67657e520e6112faf/${f}";
    in
    linkFarm "kitten-tts-2-mini" {
      "kitten_tts_2_mini.onnx" = fetchurl {
        url = hf "kitten_tts_2_mini.onnx";
        hash = "sha256-+oIcHN2Pf7/b1dHK4KdnZzhx1iaWuFr32wWam9JrQtI=";
      };
      "vocab.json" = fetchurl {
        url = hf "vocab.json";
        hash = "sha256-sAcgCsKnlzrCXFCfg0aBUHa52fM3WMsL/k3pni9Y+FE=";
      };
      # an uncompressed zip of one .npy per voice
      "voices_en" = fetchzip {
        url = hf "voices_en.npz";
        extension = "zip";
        stripRoot = false;
        hash = "sha256-FGiOvH5pHwqwvR6J0S8YW1AhKPn0SyXsWU3kTE30UxE=";
      };
      "g2p/cmu_misaki_us.json" = fetchurl {
        url = hf "g2p/cmu_misaki_us.json";
        hash = "sha256-rlZOGnbfNQEFil7JnRNdAWdZyUdQQvtsOBE3Ta7h7wQ=";
      };
      "g2p/g2p_bart_en_us/config.json" = fetchurl {
        url = hf "g2p/g2p_bart_en_us/config.json";
        hash = "sha256-jes1N/spxjzZ8g11UVrgbkyS8bbbBwOi1FvKlbM6U6Q=";
      };
      "g2p/g2p_bart_en_us/model.safetensors" = fetchurl {
        url = hf "g2p/g2p_bart_en_us/model.safetensors";
        hash = "sha256-3EoC5i1Py0u0CX7PANuJuOGhKlSaUqtq37uiILgKVcU=";
      };
    };
  # CC0 UI sound sets
  uisfx = fetchFromGitHub {
    owner = "romainsimon";
    repo = "uisfx";
    rev = "9950fe66f993a6660dab9c2651dcbcd899ffd83b";
    hash = "sha256-8nAVfndZDcR2P+LHniH/IYw14eS2RHcObBdbmOWcFh8=";
  };
in
rustPlatform.buildRustPackage {
  pname = "voice-assistant";
  version = "0.1.0";

  src = lib.fileset.toSource {
    root = ./.;
    fileset = lib.fileset.unions [
      ./Cargo.toml
      ./Cargo.lock
      ./build.rs
      ./src
      ./csrc
      ./tests/protocol
    ];
  };
  cargoLock.lockFile = ./Cargo.lock;

  nativeBuildInputs = [
    autoPatchelfHook
    makeWrapper
    pkg-config
    rustPlatform.bindgenHook
  ];
  buildInputs = [
    pipewire
    espeak-ng
    stdenv.cc.cc.lib
  ];

  env = {
    MICRO_FEATURES_SRC = microFeatures;
    TFLITE_LIB_DIR = tfliteLibDir;
    VA_WAKE_MODEL = "${placeholder "out"}/share/voice-assistant/models/alexa.tflite";
    VA_VAD_MODEL = vadModel;
    VA_ASR_MODEL = asrModel;
    VA_INTENT_MODEL = intentModel;
    # ort loads it at runtime.
    VA_ONNXRUNTIME = "${lib.getLib onnxruntime}/lib/libonnxruntime.so";
    VA_TTS_MODEL = ttsModel;
    # A private brain is started when the service is not running.
    VA_BRAIN = "${voice-assistant-brain}/bin/va-brain";
    VA_SOUNDS = "${uisfx}/packages/uisfx/sounds/${soundTheme}";
  };

  postInstall = ''
    install -Dm644 -t $out/lib ${tfliteLibDir}/libtensorflowlite_c.so
    install -Dm644 -t $out/share/voice-assistant/models ${microWakeWord}/pymicro_wakeword/models/*
    wrapProgram $out/bin/voice-assistant \
      --prefix PATH : ${
        lib.makeBinPath [
          # chimes, notifications and pausing music while listening
          pipewire
          libnotify
          playerctl
        ]
      }
  '';

  meta = {
    description = "Wake word voice assistant that drives the noctalia timer";
    license = lib.licenses.mit;
    platforms = [ "x86_64-linux" ];
    sourceProvenance = with lib.sourceTypes; [
      fromSource
      binaryNativeCode
    ];
    mainProgram = "voice-assistant";
  };
}
