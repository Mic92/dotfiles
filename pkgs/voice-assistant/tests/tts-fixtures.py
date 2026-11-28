#!/usr/bin/env python3
"""Rewrite the second and later columns of src/tts/*.tsv with what the
Python reference makes of the first: num2words for num.tsv, kittenml's
English frontend for the rest. Run after changing the model revision
or adding rows (a row with only its first column is enough).

    pip download kittenml==0.9.8 --no-deps -d /tmp/kittenml
    unzip /tmp/kittenml/*.whl -d /tmp/kittenml
    nix-shell -p 'python3.withPackages (ps: with ps; [ misaki spacy
        spacy-models.en_core_web_sm num2words transformers torch
        safetensors addict regex ])' \
        --run 'tests/tts-fixtures.py /tmp/kittenml/kittenml MODEL'

MODEL is the ttsModel of default.nix.
"""

import importlib
import json
import sys
import types
from pathlib import Path

from num2words import num2words  # ty: ignore[import-not-found]

FIXTURES = Path(__file__).parent.parent / "src" / "tts"


def frontend(kittenml: Path, model: Path):  # noqa: ANN201
    # Importing kittenml itself would pull in every model family.
    for name, path in [
        ("kittenml", kittenml),
        ("kittenml.kittentts2_tiny", kittenml / "kittentts2_tiny"),
    ]:
        module = types.ModuleType(name)
        module.__path__ = [str(path)]
        sys.modules[name] = module
    fe = importlib.import_module("kittenml.kittentts2_tiny.frontend")
    vocab = json.loads((model / "vocab.json").read_text())
    # "v2" is the phonemizer config.json of kitten-tts-2-mini names.
    return fe.Frontend("v2", vocab, str(model / "g2p"))


def rewrite(name: str, columns) -> None:  # noqa: ANN001
    path = FIXTURES / name
    rows = []
    for line in path.read_text().splitlines():
        key = line.split("\t")[0]
        rows.append("\t".join([key, *columns(key)]))
    path.write_text("\n".join(rows) + "\n")


def main() -> None:
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    front = frontend(Path(sys.argv[1]), Path(sys.argv[2]))
    bart = front.g2p("en").fallback._bart  # noqa: SLF001

    def phonemes(text: str) -> list[str]:
        chunks, _ = front(text, "en")
        if len(chunks) != 1:
            sys.exit(f"phonemes.tsv: {text!r} is not one chunk")
        return [str(c) for c in chunks]

    rewrite(
        "num.tsv",
        lambda n: [
            num2words(int(n)),
            num2words(int(n), to="ordinal"),
            num2words(int(n), to="year"),
        ],
    )
    rewrite("norm.tsv", lambda text: [front(text, "en")[1].text])
    rewrite("phonemes.tsv", phonemes)
    rewrite("bart.tsv", lambda word: [bart(word)])


if __name__ == "__main__":
    main()
