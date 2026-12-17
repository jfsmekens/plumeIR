"""Tests of plumeIR.example_data and ``plumeIR example-data`` (no network)."""

from __future__ import annotations

import hashlib
import zipfile
from pathlib import Path

import pytest

from plumeIR import example_data
from plumeIR.cli.main import main as cli_main
from plumeIR.example_data import (
    DATASETS, ExampleDataError, ExampleDataset, example_dataset, fetch_example_data,
)


def _zip(path: Path, entries: dict[str, bytes]) -> Path:
    with zipfile.ZipFile(path, "w") as zf:
        for name, data in entries.items():
            zf.writestr(name, data)
    return path


@pytest.fixture
def served(tmp_path, monkeypatch):
    """Register a small dataset whose 'download' reads a local zip."""
    def serve(entries: dict[str, bytes], folder: str = "2000-01-01/set1",
              sha: str | None = None) -> ExampleDataset:
        archive = _zip(tmp_path / "server.zip", entries)
        data = archive.read_bytes()
        ds = ExampleDataset(name="tiny", folder=folder, archive="tiny.zip",
                            sha256=sha or hashlib.sha256(data).hexdigest(), size=len(data),
                            n_files=len(entries), description="test", config="none.ini")
        monkeypatch.setitem(DATASETS, "tiny", ds)
        monkeypatch.setattr(example_data.urllib.request, "urlopen",
                            lambda url, timeout: archive.open("rb"))
        return ds
    return serve


def test_registry_is_consistent():
    for name, ds in DATASETS.items():
        assert ds.name == name
        assert len(ds.sha256) == 64 and ds.size > 0 and ds.n_files > 1
        assert ds.url.endswith(f"/releases/download/{example_data.DATA_RELEASE}/{ds.archive}")
        assert ds.config.startswith("examples/")


def test_folders_match_the_example_configs():
    """Each dataset unpacks to the data_dir its example config names."""
    from plumeIR.config.parser import read_config
    root = Path(__file__).resolve().parent.parent
    for ds in DATASETS.values():
        cfg = root / ds.config
        if not cfg.exists():
            pytest.skip(f"{ds.config} not in this tree")
        assert str(read_config(cfg)["DATA"]["data_dir"]).replace("\\", "/") == f"../data/{ds.folder}"


def test_fetch_unpacks_and_then_skips(served, tmp_path):
    served({"2000-01-01/set1/README.txt": b"hi", "2000-01-01/set1/a.spc": b"\x00\x01"})
    out = tmp_path / "data"
    target = fetch_example_data("tiny", out)
    assert target == out / "2000-01-01" / "set1"
    assert sorted(p.name for p in target.iterdir()) == ["README.txt", "a.spc"]
    assert (target / "a.spc").read_bytes() == b"\x00\x01"
    assert [p.name for p in out.iterdir()] == ["2000-01-01"]      # no temporary left
    (target / "a.spc").write_bytes(b"mine")
    assert fetch_example_data("tiny", out) == target                # present: untouched
    assert (target / "a.spc").read_bytes() == b"mine"


def test_bad_checksum_unpacks_nothing(served, tmp_path):
    served({"2000-01-01/set1/a.spc": b"x"}, sha="0" * 64)
    out = tmp_path / "data"
    with pytest.raises(ExampleDataError, match="SHA-256"):
        fetch_example_data("tiny", out)
    assert list(out.iterdir()) == []


@pytest.mark.parametrize("entry", ["2000-01-01/other/a.spc", "../a.spc", "/abs/a.spc"])
def test_entry_outside_the_dataset_is_refused(served, tmp_path, entry):
    served({entry: b"x"})
    out = tmp_path / "data"
    with pytest.raises(ExampleDataError, match="outside"):
        fetch_example_data("tiny", out)
    assert list(out.iterdir()) == []


def test_unknown_name():
    with pytest.raises(ExampleDataError, match="layer, emission, solar"):
        example_dataset("nope")


def test_download_failure_is_reported(served, tmp_path, monkeypatch):
    served({"2000-01-01/set1/a.spc": b"x"})

    def fail(url, timeout):
        raise OSError("network down")
    monkeypatch.setattr(example_data.urllib.request, "urlopen", fail)
    with pytest.raises(ExampleDataError, match="network down"):
        fetch_example_data("tiny", tmp_path)


def test_cli_lists_and_fetches(served, tmp_path, capsys):
    assert cli_main(["example-data", "--to", str(tmp_path)]) == 0
    listed = capsys.readouterr().out
    assert all(name in listed for name in DATASETS)
    served({"2000-01-01/set1/a.spc": b"x"})
    assert cli_main(["example-data", "tiny", "--to", str(tmp_path)]) == 0
    assert (tmp_path / "2000-01-01" / "set1" / "a.spc").exists()
    assert cli_main(["example-data", "nope", "--to", str(tmp_path)]) == 1

