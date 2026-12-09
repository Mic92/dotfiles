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
  background: #eef3fa url({world}) 0 0 / {world_width}px fixed;
  image-rendering: pixelated;
}}
/* Night falls on the overworld in dark mode. */
@media (prefers-color-scheme: dark) {{
  html {{ background-color: #5a6ab4; background-blend-mode: multiply; }}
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
main, .talk {{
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
main {{ position: relative; }}
h1 button {{
  margin-left: auto; padding: 0 .5rem; cursor: pointer;
  font: inherit; font-size: .85rem; font-weight: normal;
  color: var(--link); background: none; border: 2px solid var(--edge);
}}
main.rolled > :not(h1) {{ display: none; }}
main.rolled h1 {{ margin: 0; }}
canvas {{ position: fixed; inset: 0; width: 100%; height: 100%; pointer-events: none; }}
/* What the traveller finds on arriving somewhere. */
.talk {{
  position: fixed; left: 50%; bottom: 1.5rem; transform: translateX(-50%);
  width: min(36rem, calc(100% - 2rem)); box-sizing: border-box;
}}
.talk[hidden] {{ display: none; }}
.talk p {{ margin: .25rem 0 .5rem; }}
</style>
</head>
<body>
<main>
<h1><img src="{flake}" alt="">{host}</h1>
<p>Git repositories of <a href="https://tangled.org/{handle}">{handle}</a></p>
<pre>git clone https://{host}/{handle}/&lt;name&gt;
git clone ssh://git@{host}:{ssh_port}/{handle}/&lt;name&gt;</pre>
{rows}
</main>
<script type="application/json" id="world">{game}</script>
<script>{script}</script>
</body>
</html>
"""

SCRIPT = r"""
(() => {
  const world = JSON.parse(document.getElementById("world").textContent);
  const { cols, rows, tile, places } = world;
  const mod = (n, m) => ((n % m) + m) % m;
  const blocked = (x, y) => world.blocked[mod(y, rows)][mod(x, cols)] === "#";
  const placeAt = (x, y) =>
    places.find((p) => mod(x - p.x, cols) < p.size && mod(y - p.y, rows) < p.size);
  const still = matchMedia("(prefers-reduced-motion: reduce)").matches;

  const main = document.querySelector("main");
  const canvas = document.createElement("canvas");
  document.body.prepend(canvas);
  const ctx = canvas.getContext("2d");
  const hero = new Image();
  hero.src = world.hero;
  const talk = document.createElement("aside");
  talk.className = "talk";
  talk.hidden = true;
  document.body.append(talk);
  const hint = document.createElement("small");
  hint.textContent = "Click the map to wander off. ";
  main.append(hint);
  // The notice board covers a good part of the map; it rolls up like a scroll.
  const roll = document.createElement("button");
  roll.textContent = "roll up";
  roll.addEventListener("click", () => {
    roll.textContent = main.classList.toggle("rolled") ? "unroll" : "roll up";
  });
  main.querySelector("h1").append(roll);

  // The traveller starts next to the notice board.
  let at = [Math.max(1, Math.floor(main.getBoundingClientRect().left / tile) - 3), 7];
  while (blocked(...at)) at[0]++;
  let steps = [];  // [dx, dy] still to walk
  let progress = 0;  // how far into steps[0]
  let prints = [];
  let pointed = null;
  const flakes = Array.from({ length: still ? 0 : 80 }, () => ({
    x: Math.random(), y: Math.random(), fall: 0.02 + Math.random() * 0.04,
    sway: Math.random() * 6, size: Math.random() < 0.3 ? 4 : 2,
  }));

  // Shortest way over the map, which wraps around like the background does.
  function route(from, to) {
    const key = (x, y) => mod(y, rows) * cols + mod(x, cols);
    const seen = new Map([[key(...from), null]]);
    const queue = [from];
    for (const [x, y] of queue) {
      if (key(x, y) === key(...to)) {
        const path = [];
        for (let hop = seen.get(key(x, y)); hop; hop = seen.get(hop.from)) path.unshift(hop.step);
        return path;
      }
      for (const step of [[1, 0], [-1, 0], [0, 1], [0, -1]]) {
        const next = [mod(x + step[0], cols), mod(y + step[1], rows)];
        if (seen.has(key(...next)) || blocked(...next)) continue;
        seen.set(key(...next), { from: key(x, y), step });
        queue.push(next);
      }
    }
    return [];
  }

  function arrive() {
    const place = placeAt(...at);
    if (!place) return;
    const title = document.createElement("h2");
    title.textContent = place.title;
    const text = document.createElement("p");
    text.textContent = place.text;
    const link = document.createElement("a");
    link.href = place.url;
    link.textContent = "\u03bb enter";
    talk.replaceChildren(title, text, link);
    talk.hidden = false;
  }

  const tileOf = (event) =>
    [mod(Math.floor(event.clientX / tile), cols), mod(Math.floor(event.clientY / tile), rows)];
  const onMap = (event) => !event.target.closest("main, .talk");

  addEventListener("pointermove", (event) => {
    pointed = onMap(event) ? placeAt(...tileOf(event)) : null;
    document.documentElement.style.cursor = pointed ? "pointer" : "";
  });
  addEventListener("click", (event) => {
    if (!onMap(event)) return;
    talk.hidden = true;
    const to = tileOf(event);
    if (blocked(...to)) return;
    // Finish the step under way, then head for the new goal.
    const under = steps.slice(0, 1);
    const from = under.length ? [at[0] + under[0][0], at[1] + under[0][1]] : at;
    steps = under.concat(route(from, to));
  });
  addEventListener("keydown", (event) => {
    if (event.key === "Escape") talk.hidden = true;
  });
  // Pointing at a repository in the list shows where it lives.
  for (const article of document.querySelectorAll("article")) {
    const place = places.find((p) => p.url === article.querySelector("a").href);
    article.addEventListener("pointerenter", () => { pointed = place; });
    article.addEventListener("pointerleave", () => { pointed = null; });
  }

  function label(place, left, top) {
    ctx.font = "bold 12px ui-monospace, Menlo, Consolas, monospace";
    const width = ctx.measureText(place.title).width + 12;
    const x = Math.round(left + (place.x + place.size / 2) * tile - width / 2);
    const y = Math.round(top + place.y * tile - 26);
    ctx.fillStyle = "#3b2a1a";
    ctx.fillRect(x - 2, y - 2, width + 4, 24);
    ctx.fillStyle = "#f3e7c4";
    ctx.fillRect(x, y, width, 20);
    ctx.fillStyle = "#3b2a1a";
    ctx.fillText(place.title, x + 6, y + 14);
  }

  let last = performance.now();
  function frame(now) {
    const passed = Math.min(0.1, (now - last) / 1000);
    last = now;
    if (steps.length) progress += passed * 7;
    while (progress >= 1 && steps.length) {
      prints.push({ x: at[0], y: at[1], since: now });
      at = [mod(at[0] + steps[0][0], cols), mod(at[1] + steps[0][1], rows)];
      steps.shift();
      progress = steps.length ? progress - 1 : 0;
      if (!steps.length) arrive();
    }
    prints = prints.filter((print) => now - print.since < 8000);

    const scale = devicePixelRatio || 1;
    if (canvas.width !== innerWidth * scale || canvas.height !== innerHeight * scale) {
      canvas.width = innerWidth * scale;
      canvas.height = innerHeight * scale;
    }
    ctx.setTransform(scale, 0, 0, scale, 0, 0);
    ctx.clearRect(0, 0, innerWidth, innerHeight);
    ctx.imageSmoothingEnabled = false;
    const [dx, dy] = steps[0] ?? [0, 0];
    const bob = steps.length && Math.floor(now / 120) % 2 ? 3 : 0;
    // The background repeats, and so does everything that lives on it.
    for (let left = -cols * tile; left < innerWidth; left += cols * tile) {
      for (let top = -rows * tile; top < innerHeight; top += rows * tile) {
        for (const print of prints) {
          ctx.fillStyle = `rgba(82, 119, 195, ${0.6 * (1 - (now - print.since) / 8000)})`;
          ctx.fillRect(left + print.x * tile + 6, top + print.y * tile + 12, 3, 3);
          ctx.fillRect(left + print.x * tile + 15, top + print.y * tile + 18, 3, 3);
        }
        ctx.drawImage(
          hero,
          Math.round(left + (at[0] + dx * progress) * tile),
          Math.round(top + (at[1] + dy * progress) * tile) - 6 - bob,
          tile, tile,
        );
        if (pointed) label(pointed, left, top);
      }
    }
    ctx.fillStyle = "#fff";
    for (const flake of flakes) {
      flake.y = (flake.y + flake.fall * passed * 3) % 1;
      const x = flake.x * innerWidth + Math.sin(now / 1500 + flake.sway) * 12;
      ctx.fillRect(Math.round(x), Math.round(flake.y * innerHeight), flake.size, flake.size);
    }
    requestAnimationFrame(frame);
  }
  requestAnimationFrame(frame);
})();
"""

PALETTE = {
    ".": "000000",  # transparent
    "A": "5277c3", "B": "7ebae4",  # Nix; also deep water
    "s": "eef3fa", "S": "d5dff0", "x": "ffffff",  # snow
    "t": "1f5a3a", "T": "2f7a4a", "b": "6b4423",  # pine
    "i": "a9d3f0", "I": "d2ebfb",  # ice
    "p": "c9d6e8", "P": "aebcd2",  # pebbles
    "m": "7c8494", "M": "565d6e", "k": "2b2233",  # rock, outlines
    "r": "c83828", "R": "902018", "c": "f0e0b0", "D": "5a3a1a",  # cottage
    "y": "ffd75a", "g": "e8b830", "G": "a87818", "f": "f2c9a0",  # light, gold, skin
}  # fmt: skip
TILE = 8
TILES = {
    "snow": "ssssssss ssSsssss ssssssss ssssssxs ssssssss sSssssss ssssSsss ssssssss",
    "drift": "ssssssss ssssssss ssssxsss ssssssss ssssssss ssSsssss ssssssss ssssssss",
    "pine": "sssxxsss sssttsss ssxTtxss sstTTtss sxTTTtxs stTTTTts sssbbsss sssbbsss",
    "deep": "AAAAAAAA AAAAAAAA AABBAAAA AAAAAAAA AAAAAAAA AAAAAABB AAAAAAAA AAAAAAAA",
    "ice": "iiiiiiii iIIiiiii iiiiiBii iiiiBiii iiiiiiii iiiiiIIi iBiiiiii iiiiiiii",
    "shore": "pppppppp ppPppppp pppppppp pppppPpp pppppppp pPpppppp ppppppPp pppppppp",
    "mountain": "sssxxsss ssxxxMss ssmxmMss smmmmMMs smmmmMMs mmmmmMMM mmmmmMMM mmmmmMMM",
    "cottage": "ssssssss ssxxxxss sxrrrrxs RRRRRRRR sccccccs scyDDccs sccDDccs ssssssss",
    "nixcottage": "ssssssss ssxxxxss sxBBBBxs AAAAAAAA sccccccs scyDDccs sccDDccs ssssssss",
}
HERO: list[str] = [
    "..kkkk..",
    ".kffffk.",
    ".kffffk.",
    "..AAAA..",
    ".ABAABA.",
    "..AAAA..",
    "..b..b..",
    "..b..b..",
]
# Places on the map that stand for projects living elsewhere. Each is two
# tiles wide and high.
LANDMARKS = [
    {
        "title": "nixos-anywhere",
        "url": "https://github.com/nix-community/nixos-anywhere",
        "text": "A portal hums in the snow. Step through and you wake up on"
        " some far-away machine, freshly installed.",
        "sprite": """
            ....mmmmmmmm....
            ...mMMMMMMMMm...
            ..mMMBBBBBBMMm..
            .mMMBBAAAABBMMm.
            .mMBBAABBAABBMm.
            .mMBAABBBBAABMm.
            .mMBABBxxBBABMm.
            .mMBABxxxxBABMm.
            .mMBABxxxxBABMm.
            .mMBABBxxBBABMm.
            .mMBAABBBBAABMm.
            .mMBBAABBAABBMm.
            .mMBBBAAAABBBMm.
            .mMBBBBBBBBBBMm.
            .mMMBBBBBBBBMMm.
            .MMMMMMMMMMMMMM.
        """,
    },
    {
        "title": "disko",
        "url": "https://github.com/nix-community/disko",
        "text": "Somebody hung a mirror ball out here. Disks come to get"
        " partitioned, declaratively, and nobody leaves unformatted.",
        "sprite": """
            ................
            .......kk.......
            .......kk.......
            .....kkkkkk.....
            ....kxImxImk....
            ...kmxImxImxk...
            ...kImxImxImk...
            ...kxImxImxIk...
            ...kmxImxImxk...
            ....kmxImxIk....
            .....kkkkkk.....
            ..r..........B..
            .....y....r.....
            ..B.....y.....y.
            .......B...r....
            ................
        """,
    },
    {
        "title": "sops-nix",
        "url": "https://github.com/Mic92/sops-nix",
        "text": "A locked chest. It only opens for machines that bring the"
        " right key, and it will not tell you what is inside.",
        "sprite": """
            ................
            ................
            ..kkkkkkkkkkkk..
            .kbbbbbbbbbbbbk.
            .kbGGGGGGGGGGbk.
            .kbbbbbbbbbbbbk.
            .kkkkkkkkkkkkkk.
            .kbbbbbggbbbbbk.
            .kbbbbgkkgbbbbk.
            .kGGGGgkkgGGGGk.
            .kbbbbbggbbbbbk.
            .kbbbbbbbbbbbbk.
            .kbbbbbbbbbbbbk.
            .kkkkkkkkkkkkkk.
            ................
            ................
        """,
    },
    {
        "title": "harmonia",
        "url": "https://github.com/nix-community/harmonia",
        "text": "A golden harp plays by itself. Whoever asks it nicely gets"
        " served a store path, already built.",
        "sprite": """
            ................
            ....gg..........
            ...gGgg.........
            ...gG.ggg.......
            ...gG.M.ggg.....
            ...gG.M.M.gg....
            ...gG.M.M.Mgg...
            ...gG.M.M.M.gg..
            ...gG.M.M.M.Mg..
            ...gG.M.M.M.gg..
            ...gG.M.M.Mgg...
            ...gG.M.M.gg....
            ...gGgggggg.....
            ..gGGGGGGg......
            ..gggggggg......
            ................
        """,
    },
    {
        "title": "nixpkgs-review",
        "url": "https://github.com/Mic92/nixpkgs-review",
        "text": "The watchtower on the road to nixpkgs. The lookout builds"
        " every pull request that passes before waving it through.",
        "sprite": """
            .......rr.......
            ......rrrr......
            .....rrrrrr.....
            ....RRRRRRRR....
            .....mmmmmm.....
            .....mkymkm.....
            .....mmmmmm.....
            .....mMmmMm.....
            .....mmmmmm.....
            .....mmkymm.....
            .....mmmmmm.....
            .....mMmmMm.....
            .....mmmmmm.....
            ....mmmDDmmm....
            ....mmmDDmmm....
            ....MMMMMMMM....
        """,
    },
    {
        "title": "nixbot",
        "url": "https://github.com/Mic92/nixbot",
        "text": "A tireless little robot. It builds every commit that"
        " wanders by and reports back, green or red.",
        "sprite": """
            .......kk.......
            .......kk.......
            ....kkkkkkkk....
            ...kmmmmmmmmk...
            ...kmBBmmBBmk...
            ...kmBBmmBBmk...
            ...kmmmmmmmmk...
            ...kmmkkkkmmk...
            ....kkkkkkkk....
            ..kkMMMMMMMMkk..
            .kmkMMyMMMMMkmk.
            .kmkMMMMMMMMkmk.
            .kk.kMMMMMMk.kk.
            ....kmk..kmk....
            ....kmk..kmk....
            ...kkkk..kkkk...
        """,
    },
]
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
SHORE = [(0.36, "deep"), (0.42, "ice"), (0.45, "shore")]
PEAKS = 0.66
WOODS = 0.58
MEADOWS = ["snow", "drift"]
BLOCKED = {"deep", "mountain"}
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


def terrain() -> list[list[str]]:
    rng = random.Random(HOST)  # noqa: S311
    coarse, fine, woods = noise(rng, 16), noise(rng, 4), noise(rng, 4)
    tiles = []
    for y in range(WORLD_H):
        row = []
        for x in range(WORLD_W):
            height = 0.7 * coarse[y][x] + 0.3 * fine[y][x]
            tile = next((name for limit, name in SHORE if height < limit), None)
            if tile is None:
                tile = "mountain" if height > PEAKS else "snow"
            if tile == "snow":
                tile = "pine" if woods[y][x] > WOODS else rng.choice(MEADOWS)
            row.append(tile)
        tiles.append(row)
    return tiles


def world(repos: list[dict[str, Any]]) -> dict[str, Any]:
    """Lay out the overworld; it only changes when a repository comes or goes."""
    tiles = terrain()
    pixels = {name: rows.split() for name, rows in TILES.items()}
    places = []

    def settle(seed: str, size: int) -> tuple[int, int]:
        """Find a clearing of meadow, the same one on every run."""
        spot = random.Random(seed)  # noqa: S311
        while True:
            x, y = spot.randrange(WORLD_W - size), spot.randrange(WORLD_H - size)
            if all(
                tiles[y + dy][x + dx] in MEADOWS
                for dy in range(size)
                for dx in range(size)
            ):
                return x, y

    for mark in LANDMARKS:
        x, y = settle(mark["title"], 2)
        sprite = mark["sprite"].replace(".", "s").split()
        for dy in range(2):
            for dx in range(2):
                name = f"{mark['title']}{dy}{dx}"
                pixels[name] = [
                    row[dx * TILE :][:TILE] for row in sprite[dy * TILE :][:TILE]
                ]
                tiles[y + dy][x + dx] = name
        places.append(
            {k: mark[k] for k in ("title", "text", "url")} | {"x": x, "y": y, "size": 2}
        )
    for repo in sorted(repos, key=lambda r: r["path"]):
        x, y = settle(repo["path"], 1)
        tiles[y][x] = "nixcottage" if repo["language"] == "Nix" else "cottage"
        places.append(
            {
                "title": repo["label"],
                "text": repo["description"],
                "url": f"https://tangled.org/{repo['path']}",
                "x": x,
                "y": y,
                "size": 1,
            }
        )
    return {
        "image": [
            "".join(pixels[tile][line] for tile in row)
            for row in tiles
            for line in range(TILE)
        ],
        "blocked": ["".join(".#"[t in BLOCKED] for t in row) for row in tiles],
        "places": places,
    }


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
        r["path"] = urllib.parse.quote(f"{r['owner']}/{r['name']}")
        r["label"] = (
            r["name"] if r["owner"] == OWNER_HANDLE else f"{r['owner']}/{r['name']}"
        )
        meta = " · ".join(filter(None, [r["language"], r["pushed"]]))
        rows.append(
            f'<article><h2><a href="https://tangled.org/{r["path"]}">'
            f"{escape(r['label'])}</a></h2>"
            f"<p>{escape(r['description'])}</p><small>{escape(meta)}</small></article>"
        )

    def embed(rows: list[str]) -> str:
        return "data:image/png;base64," + base64.b64encode(png(rows)).decode()

    land = world(repos)
    game = {
        "cols": WORLD_W,
        "rows": WORLD_H,
        "tile": TILE * ZOOM,
        "blocked": land["blocked"],
        "places": land["places"],
        "hero": embed(HERO),
    }
    return PAGE.format(
        host=escape(HOST),
        handle=escape(OWNER_HANDLE),
        ssh_port=escape(SSH_PORT),
        world=embed(land["image"]),
        flake=embed(SNOWFLAKE),
        world_width=WORLD_W * TILE * ZOOM,
        rows="\n".join(rows),
        # "</" would end the script element early.
        game=json.dumps(game).replace("</", "<\\/"),
        script=SCRIPT,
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
