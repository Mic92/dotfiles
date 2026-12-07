import base64
import sys
from pathlib import Path

from cryptography.hazmat.primitives import serialization
from cryptography.hazmat.primitives.asymmetric.ed25519 import Ed25519PrivateKey

Z32 = "ybndrfg8ejkmcpqxot1uwisza345h769"
STD = "ABCDEFGHIJKLMNOPQRSTUVWXYZ234567"


def z32_encode(data: bytes) -> str:
    b32 = base64.b32encode(data).decode().rstrip("=")
    return b32.translate(str.maketrans(STD, Z32))


key = Ed25519PrivateKey.generate()
private = key.private_bytes(
    serialization.Encoding.Raw,
    serialization.PrivateFormat.Raw,
    serialization.NoEncryption(),
)
public = key.public_key().public_bytes(
    serialization.Encoding.Raw, serialization.PublicFormat.Raw
)
Path(sys.argv[1]).write_text(z32_encode(private))
Path(sys.argv[2]).write_text(z32_encode(public))
