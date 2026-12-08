import json
from pathlib import Path

import pytest
from retiolum_hosts_sync import sync


def write(path: Path, hosts: object) -> Path:
    path.write_text(json.dumps(hosts))
    return path


@pytest.fixture
def built(tmp_path: Path) -> Path:
    return write(
        tmp_path / "built.json", {"eve": "Subnet = 1\n", "eva": "Subnet = 2\n"}
    )


def names(directory: Path) -> set[str]:
    return {p.name for p in directory.iterdir()}


def test_uses_the_built_hosts_without_a_bunker_file(
    tmp_path: Path, built: Path
) -> None:
    hosts = tmp_path / "hosts"
    assert sync("eve", hosts, [tmp_path / "missing.json", built])
    assert (hosts / "eva").read_text() == "Subnet = 2\n"
    assert (hosts / "eva").stat().st_mode & 0o777 == 0o644


def test_bunker_wins_and_removes_what_it_does_not_list(
    tmp_path: Path, built: Path
) -> None:
    hosts = tmp_path / "hosts"
    sync("eve", hosts, [built])
    inode = hosts.stat().st_ino
    bunker = write(
        tmp_path / "bunker.json",
        {"eve": "Subnet = 1\n", "evo": "Subnet = 3\n", "../x": "bad"},
    )

    assert sync("eve", hosts, [bunker, built])
    assert names(hosts) == {"eve", "evo"}
    assert not (tmp_path / "x").exists()
    assert hosts.stat().st_ino == inode
    # Nothing of the temporary directory is left next to it.
    assert names(tmp_path) == {"hosts", "built.json", "bunker.json"}

    assert not sync("eve", hosts, [bunker, built])


@pytest.mark.parametrize(
    "content", ['{"evo": "Subnet = 3\\n"}', "garbage", "[]", '{"eve": 1}']
)
def test_falls_back_when_the_bunker_file_would_lock_us_out(
    tmp_path: Path, built: Path, content: str
) -> None:
    hosts = tmp_path / "hosts"
    bunker = tmp_path / "bunker.json"
    bunker.write_text(content)
    sync("eve", hosts, [bunker, built])
    assert names(hosts) == {"eve", "eva"}


def test_fails_and_keeps_the_hosts_without_a_usable_source(
    tmp_path: Path, built: Path
) -> None:
    hosts = tmp_path / "hosts"
    sync("eve", hosts, [built])
    with pytest.raises(SystemExit):
        sync("eve", hosts, [tmp_path / "missing.json"])
    assert names(hosts) == {"eve", "eva"}
