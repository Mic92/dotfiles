"""Keep a directory of tinc host files in line with a JSON file of them."""

import argparse
import json
import re
import sys
import tempfile
from pathlib import Path

NODE_NAME = re.compile(r"[A-Za-z0-9_-]+")


def load_hosts(source: Path, node: str) -> dict[str, str] | None:
    """Return the host files of `source`, or None when it cannot be used.

    A source without the own node would lock this host out of the network.
    """
    try:
        data = json.loads(source.read_text())
    except (OSError, ValueError) as e:
        print(f"skipping {source}: {e}", file=sys.stderr)
        return None
    if not isinstance(data, dict):
        print(f"skipping {source}: not an object of host files", file=sys.stderr)
        return None
    hosts: dict[str, str] = {}
    for name, content in data.items():
        if not isinstance(name, str) or not isinstance(content, str):
            print(f"skipping {source}: not an object of host files", file=sys.stderr)
            return None
        if NODE_NAME.fullmatch(name):
            hosts[name] = content
        else:
            print(f"skipping host with odd name: {name!r}", file=sys.stderr)
    if node not in hosts:
        print(f"skipping {source}: no host file for {node}", file=sys.stderr)
        return None
    return hosts


def write_hosts(directory: Path, hosts: dict[str, str]) -> bool:
    """Make `directory` hold exactly `hosts` and tell whether it changed.

    tincd may hold a Landlock rule on the directory itself, so the files
    are replaced one by one and the directory stays the same.
    """
    directory.mkdir(parents=True, exist_ok=True)
    directory.chmod(0o755)
    changed = False
    with tempfile.TemporaryDirectory(
        prefix=f"{directory.name}.", dir=directory.parent
    ) as tmp:
        for name, content in hosts.items():
            target = directory / name
            if target.is_file() and target.read_text() == content:
                continue
            new = Path(tmp) / name
            new.write_text(content)
            new.chmod(0o644)
            new.replace(target)
            changed = True
    for path in directory.iterdir():
        if path.is_file() and path.name not in hosts:
            path.unlink()
            changed = True
    return changed


def sync(node: str, directory: Path, sources: list[Path]) -> bool:
    """Fill `directory` from the first usable source."""
    for source in sources:
        hosts = load_hosts(source, node)
        if hosts is not None:
            return write_hosts(directory, hosts)
    msg = "no usable host files"
    raise SystemExit(msg)


def main() -> None:
    parser = argparse.ArgumentParser(
        description="Write the tinc host files of the first usable JSON file to a"
        " directory and print 'changed' when the directory differs afterwards."
    )
    parser.add_argument("node", help="name of this node, which a source must contain")
    parser.add_argument("directory", type=Path)
    parser.add_argument("sources", type=Path, nargs="+", metavar="json")
    args = parser.parse_args()
    if sync(args.node, args.directory, args.sources):
        print("changed")
