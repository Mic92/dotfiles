import base64
import sys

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
with open(sys.argv[1], "w") as f:
    f.write(z32_encode(private))
with open(sys.argv[2], "w") as f:
    f.write(z32_encode(public))
