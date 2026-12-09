"""Write the homepage of the knot: a plain list of its repositories.

The indexing is adapted from https://github.com/pinpox/nixos
(clan-service-modules/tangled), GPL-3.0.

Lists the knot's repos (one request), and only for repos whose atproto rev
changed since the last run (the knot bumps it on every push) asks the knot
for the manifest, the branches (newest commit time) and the languages.
"""

import base64
import json
import os
import random
import struct
import time
import urllib.error
import urllib.parse
import urllib.request
import zlib
from datetime import datetime
from html import escape
from http import HTTPStatus
from pathlib import Path
from typing import Any

KNOT = os.environ["KNOT_URL"]  # local knot, e.g. http://127.0.0.1:5555
HOST = os.environ["KNOT_HOST"]
SSH_PORT = os.environ["KNOT_SSH_PORT"]
OWNER = os.environ["OWNER_DID"]
OWNER_HANDLE = os.environ["OWNER_HANDLE"]
OUT = Path(os.environ["STATE_DIRECTORY"]) / "index.html"
# Bump the version when describe() changes, to re-read every repo once.
STATE = Path(os.environ["STATE_DIRECTORY"]) / "state-v1.json"
PACE = 0.12  # stays under the knot's 10 requests/s for unauthenticated peers
# Languages are computed after a push and don't bump the rev, so entries are
# also re-read after this long.
MAX_AGE = 6 * 3600
ATTEMPTS = 6

PAGE = """<!DOCTYPE html>
<html lang="en">
<head>
<meta charset="utf-8">
<meta name="viewport" content="width=device-width, initial-scale=1">
<title>{host}</title>
<style>
html {{
  background: #58a838 url(data:image/png;base64,{world}) 0 0 / {world_width}px;
  image-rendering: pixelated;
}}
/* Night falls on the overworld in dark mode. */
@media (prefers-color-scheme: dark) {{
  html {{ background-color: #3a4a9c; background-blend-mode: multiply; }}
}}
body {{
  --paper: light-dark(#f3e7c4, #20263a);
  --ink: light-dark(#3b2a1a, #e6e1d3);
  --edge: light-dark(#5a3a1a, #c9d4f0);
  --inset: light-dark(#e4d4a8, #151a2a);
  --link: light-dark(#3d62b3, #7ebae4);
  --muted: light-dark(#6e5a3f, #9aa6c4);
  color-scheme: light dark;
  margin: 3rem auto; padding: 0 1rem; max-width: 44rem;
  color: var(--ink); font: 1rem/1.5 ui-monospace, Menlo, Consolas, monospace;
}}
/* A parchment notice board by day, a lantern-lit one by night. */
main {{
  padding: 1rem 1.5rem; background: var(--paper);
  border: 3px solid var(--edge); border-radius: 4px;
  box-shadow: 0 0 0 3px #1b140c, inset 0 0 0 2px var(--inset);
}}
a {{ color: var(--link); text-decoration: none; }}
a:hover {{ text-decoration: underline; }}
h1 {{ display: flex; align-items: center; gap: .75rem; margin: 0 0 .5rem; font-size: 1.25rem; }}
h1 img {{ width: 64px; image-rendering: pixelated; }}
h2 {{ margin: 0; font-size: 1.1rem; }}
p {{ margin: 0 0 1rem; }}
pre {{ margin: 0 0 1.5rem; padding: .5rem; overflow-x: auto; background: var(--inset); font: inherit; font-size: .8rem; }}
article {{ position: relative; margin: 0 0 1rem 1.5rem; }}
article p {{ margin: 0; }}
/* The menu cursor points at the repository under the pointer. */
article:hover::before, article:focus-within::before {{
  content: "\03BB"; position: absolute; left: -1.5rem; color: var(--link); font-weight: bold;
}}
small {{ color: var(--muted); font-size: .85rem; }}
</style>
</head>
<body>
<main>
<h1><img src="data:image/png;base64,{flake}" alt="">{host}</h1>
<p>Git repositories of <a href="https://tangled.org/{handle}">{handle}</a></p>
<pre>git clone https://{host}/{handle}/&lt;name&gt;
git clone ssh://git@{host}:{ssh_port}/{handle}/&lt;name&gt;</pre>
{rows}
</main>
</body>
</html>
"""

PALETTE = {
    ".": "000000",  # transparent
    "A": "5277c3", "B": "7ebae4",  # Nix
    "g": "58a838", "G": "48902c", "l": "70c048",  # grass
    "t": "1f6b2a", "T": "2f8c36", "h": "58b848", "b": "6b4423",  # tree
    "d": "2858b8", "w": "3878d8", "W": "68a8f0",  # water
    "s": "e8d088", "S": "c8b068",  # sand
    "m": "8a8a92", "M": "5c5c68", "n": "f0f0f8",  # mountain
    "r": "c83828", "R": "902018", "c": "f0e0b0", "D": "5a3a1a",  # cottage
}  # fmt: skip
TILE = 8
TILES = {
    "grass": "gggggggg ggGggggg gggggggg gggggglg gggggggg gGgggggg ggggGggg gggggggg",
    "meadow": "gggggggg gggggggg gggglggg gggggggg gggggggg ggGggggg gggggggg gggggggg",
    "tree": "ggtttggg gtThTtgg tThTTTtg tTTTTTtg tTTTTttg gttttttg gggbbggg gggbbggg",
    "deep": "dddddddd dddddddd ddwwdddd dddddddd dddddddd ddddddww dddddddd dddddddd",
    "water": "wwwwwwww wWWwwwww wwwwwwww wwwwwWWw wwwwwwww wwwwwwww wWWwwwww wwwwwwww",
    "sand": "ssssssss ssSsssss ssssssss sssssSss ssssssss sSssssss ssssssSs ssssssss",
    "mountain": "gggnnggg ggnnnMgg ggmnmMgg gmmmmMMg gmmmmMMg mmmmmMMM mmmmmMMM mmmmmMMM",
    "cottage": "gggggggg ggrrrrgg grrrrrrg RRRRRRRR gccccccg gccDDccg gccDDccg gggggggg",
    "nixcottage": "gggggggg ggBBBBgg gBBBBBBg AAAAAAAA gccccccg gccDDccg gccDDccg gggggggg",
}
# The Nix logo, traced from the 32x32 icon of nixos-icons.
SNOWFLAKE = [
    "........AA.....BBB....BB........",
    ".......AAAA....BBBB..BBBB.......",
    "........AAA.....BBB..BBB........",
    "........AAAA....BBBBBBBB........",
    ".........AAA.....BBBBBB.........",
    ".....AAAAAAAAAAAABBBBBB.........",
    "....AAAAAAAAAAAAAABBBB.....A....",
    "....AAAAAAAAAAAAAAABBB....AA....",
    ".........AAAA......BBBB...AAA...",
    ".........BBB........BBB..AAAA...",
    "........BBBB........BBBBAAAA....",
    ".......BBBB..........BBBAAA.....",
    ".BBBBBBBBB............BAAAAAAAA.",
    "BBBBBBBBBB............AAAAAAAAAA",
    "BBBBBBBBBA............AAAAAAAAAA",
    ".BBBBBBBBA............AAAAAAAAA.",
    ".....BBBAAA..........AAAA.......",
    "....BBBBAAAA........AAAA........",
    "...BBBB..AAA........AAA.........",
    "...BBB...AAAA......BABB.........",
    "....BB....AAAABBBBBBBBBBBBBB....",
    "....B.....AAAABBBBBBBBBBBBBB....",
    ".........AAAAAABBBBBBBBBBBB.....",
    ".........AAAAAA.....BBB.........",
    "........AAAAAAAA....BBBB........",
    "........AAA..AAA.....BBB........",
    ".......AAAA..AAAA....BBBB.......",
    "........AA....AAA.....BB........",
]
WORLD_W, WORLD_H = 64, 48  # in tiles
# Terrain by height, from the sea floor up.
SHORE = [(0.36, "deep"), (0.42, "water"), (0.45, "sand")]
PEAKS = 0.66
WOODS = 0.58
MEADOWS = ["grass", "meadow"]
ZOOM = 3


def noise(rng: random.Random, cell: int) -> list[list[float]]:
    """Smooth noise over the world that wraps around, so the map tiles."""
    cols, rows = WORLD_W // cell, WORLD_H // cell
    lattice = [[rng.random() for _ in range(cols)] for _ in range(rows)]

    def at(x: int, y: int) -> float:
        fx, fy = x % cell / cell, y % cell / cell
        fx, fy = fx * fx * (3 - 2 * fx), fy * fy * (3 - 2 * fy)
        x0, y0 = x // cell, y // cell
        x1, y1 = (x0 + 1) % cols, (y0 + 1) % rows
        top = lattice[y0][x0] * (1 - fx) + lattice[y0][x1] * fx
        bottom = lattice[y1][x0] * (1 - fx) + lattice[y1][x1] * fx
        return top * (1 - fy) + bottom * fy

    return [[at(x, y) for x in range(WORLD_W)] for y in range(WORLD_H)]


def world(repos: list[dict[str, Any]]) -> list[str]:
    """Lay out the overworld; it only changes when a repository comes or goes."""
    rng = random.Random(HOST)  # noqa: S311
    coarse, fine, woods = noise(rng, 16), noise(rng, 4), noise(rng, 4)
    tiles = []
    for y in range(WORLD_H):
        row = []
        for x in range(WORLD_W):
            height = 0.7 * coarse[y][x] + 0.3 * fine[y][x]
            tile = next((name for limit, name in SHORE if height < limit), None)
            if tile is None:
                tile = "mountain" if height > PEAKS else "grass"
            if tile == "grass":
                tile = "tree" if woods[y][x] > WOODS else rng.choice(MEADOWS)
            row.append(tile)
        tiles.append(row)
    for repo in sorted(repos, key=lambda r: r["name"]):
        spot = random.Random(repo["name"])  # noqa: S311
        while True:
            x, y = spot.randrange(WORLD_W), spot.randrange(WORLD_H)
            if tiles[y][x] in MEADOWS:
                tiles[y][x] = "nixcottage" if repo["language"] == "Nix" else "cottage"
                break
    pixels = {name: rows.split() for name, rows in TILES.items()}
    return [
        "".join(pixels[tile][line] for tile in row)
        for row in tiles
        for line in range(TILE)
    ]


def png(rows: list[str]) -> bytes:
    colours = list(PALETTE)
    raw = b"".join(b"\0" + bytes(colours.index(c) for c in row) for row in rows)

    def chunk(kind: bytes, data: bytes) -> bytes:
        body = kind + data
        return struct.pack(">I", len(data)) + body + struct.pack(">I", zlib.crc32(body))

    header = struct.pack(">IIBBBBB", len(rows[0]), len(rows), 8, 3, 0, 0, 0)
    return (
        b"\x89PNG\r\n\x1a\n"
        + chunk(b"IHDR", header)
        + chunk(b"PLTE", bytes.fromhex("".join(PALETTE.values())))
        + chunk(b"tRNS", b"\0")
        + chunk(b"IDAT", zlib.compress(raw, 9))
        + chunk(b"IEND", b"")
    )


def get_json(url: str) -> dict[str, Any] | None:
    for attempt in range(ATTEMPTS):
        time.sleep(PACE)
        try:
            with urllib.request.urlopen(url, timeout=60) as res:  # noqa: S310
                return json.loads(res.read())
        except urllib.error.HTTPError as err:
            if err.code == HTTPStatus.TOO_MANY_REQUESTS:
                time.sleep(float(err.headers.get("Retry-After") or 2**attempt))
                continue
            if err.code == HTTPStatus.NOT_FOUND:
                return None
            raise
    msg = f"{url}: still rate limited"
    raise RuntimeError(msg)


def xrpc(method: str, **params: str | int) -> dict[str, Any]:
    return get_json(f"{KNOT}/xrpc/{method}?{urllib.parse.urlencode(params)}") or {}


def list_repos() -> list[dict[str, Any]]:
    repos: list[dict[str, Any]] = []
    cursor = None
    while True:
        params: dict[str, str | int] = {"limit": 1000}
        if cursor:
            params["cursor"] = cursor
        page = xrpc("com.atproto.sync.listRepos", **params)
        repos.extend(page.get("repos", []))
        cursor = page.get("cursor")
        if not cursor:
            return repos


def handle_of(did: str) -> str:
    if did == OWNER:
        return OWNER_HANDLE
    aliases = (get_json(f"https://plc.directory/{did}") or {}).get("alsoKnownAs", [])
    return next((a[5:] for a in aliases if a.startswith("at://")), did)


def describe(did: str) -> dict[str, Any] | None:
    records = xrpc(
        "com.atproto.repo.listRecords",
        repo=did,
        collection="org.tangled.repo.manifest",
        limit=1,
    ).get("records", [])
    manifest = records[0]["value"] if records else None
    if not manifest or not manifest.get("declaration", {}).get("name"):
        return None  # nothing to show without a name
    listing = xrpc("org.tangled.git.listBranches", repo=did, limit=100)
    branches = listing.get("branches", [])
    # The default branch's head; side branches (bots, stale PRs) would make
    # old projects look active. Newest branch only if the default is missing.
    default = [b for b in branches if b.get("name") == listing.get("defaultBranch")]
    times = [
        b["committer"]["when"]
        for b in (default or branches)
        if (b.get("committer") or {}).get("when")
    ]
    languages = xrpc("org.tangled.git.listLanguages", repo=did).get("languages", [])
    top = max(languages, key=lambda lang: lang.get("size", 0), default=None)
    return {
        "name": manifest["declaration"]["name"],
        "owner": handle_of(manifest["declaration"].get("owner") or OWNER),
        "description": manifest.get("description") or "",
        # Stamps carry offsets, so compare instants.
        "pushed": max(map(datetime.fromisoformat, times)).date().isoformat()
        if times
        else "",
        "language": top["name"] if top and top.get("size") else "",
    }


def render(repos: list[dict[str, Any]]) -> str:
    rows = []
    for r in sorted(repos, key=lambda r: (r["pushed"], r["name"]), reverse=True):
        path = urllib.parse.quote(f"{r['owner']}/{r['name']}")
        label = r["name"] if r["owner"] == OWNER_HANDLE else f"{r['owner']}/{r['name']}"
        meta = " · ".join(filter(None, [r["language"], r["pushed"]]))
        rows.append(
            f'<article><h2><a href="https://tangled.org/{path}">{escape(label)}</a></h2>'
            f"<p>{escape(r['description'])}</p><small>{escape(meta)}</small></article>"
        )
    return PAGE.format(
        host=escape(HOST),
        handle=escape(OWNER_HANDLE),
        ssh_port=escape(SSH_PORT),
        world=base64.b64encode(png(world(repos))).decode(),
        flake=base64.b64encode(png(SNOWFLAKE)).decode(),
        world_width=WORLD_W * TILE * ZOOM,
        rows="\n".join(rows),
    )


def main() -> None:
    state = json.loads(STATE.read_text()) if STATE.exists() else {}
    fresh: dict[str, dict[str, Any]] = {}
    changed = failed = 0
    for repo in list_repos():
        did, rev = repo["did"], repo.get("rev")
        cached = state.get(did)
        if (
            cached
            and cached["rev"] == rev
            and time.time() - cached.get("checked", 0) < MAX_AGE
        ):
            fresh[did] = cached
            continue
        try:
            fresh[did] = {"rev": rev, "checked": time.time(), "repo": describe(did)}
            changed += 1
        except (OSError, RuntimeError, ValueError) as err:
            # Keep what we had (stale rev, so it is retried next run).
            print(f"{did}: {err}", flush=True)
            failed += 1
            if cached:
                fresh[did] = cached
    page = render([entry["repo"] for entry in fresh.values() if entry["repo"]])
    if not OUT.exists() or OUT.read_text() != page:
        tmp = OUT.with_suffix(".tmp")
        tmp.write_text(page)
        tmp.chmod(0o644)
        tmp.replace(OUT)
    STATE.write_text(json.dumps(fresh))
    print(f"{len(fresh)} repos, {changed} refreshed, {failed} failed", flush=True)


if __name__ == "__main__":
    main()
