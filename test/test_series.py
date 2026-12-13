"""
Tests for the run as a library call (``plumeIR.series.run``) and reopening a
results folder (``plumeIR.series.results.load_results``).

The reference build, the spectra and the fits are replaced, as in
``test_cli.py``; what is tested is what the library writes and returns.

Run with:  pytest test/test_series.py -v
"""

from __future__ import annotations

import shutil
from pathlib import Path

import pytest

import plumeIR.series.run as series_run
from plumeIR.config.builder import build_from_raw
from plumeIR.config.parser import read_config
from plumeIR.exceptions import ConfigError, PlumeIRError, ResultsFolderError
from plumeIR.series.results import SeriesResults, load_results
from test_cli import _LAYER_INI, _fake_setup, _items


def _ini(tmp_path: Path, retr: str = "") -> Path:
    """
    A layer config whose data folder is ``tmp_path/data``, naming a self file
    there (a key whose file must exist when a run starts).
    """
    data = tmp_path / "data"
    data.mkdir(exist_ok=True)
    (data / "self.spc").write_bytes(b"")
    retr = f"{retr}\n\n*PREPROCESS\nself_file : {data / 'self.spc'}\n"
    path = tmp_path / "run.ini"
    path.write_text(_LAYER_INI.format(data_dir=data, geom="", retr=retr, atm="H2O"),
                    encoding="utf-8")
    return path


@pytest.fixture
def patched(monkeypatch):
    """The library run with the reference build, loading and fitting replaced."""
    seen: dict = {}

    def fake_prepare(cfg, *, recompute=False, cache_dir=None):
        seen["cfg"] = cfg
        return _fake_setup()

    def fake_stream(s, *, parallel=False, n_workers=None, sigma=None):
        seen["parallel"] = parallel
        return _items(s)

    monkeypatch.setattr(series_run, "prepare_run", fake_prepare)
    monkeypatch.setattr(series_run, "require_rfm", lambda: None)
    monkeypatch.setattr(series_run, "stream_run", fake_stream)
    return seen


def _folder(parent: Path) -> Path:
    found = [p for p in parent.iterdir() if p.is_dir()]
    assert len(found) == 1, found
    return found[0]


class TestRun:

    def test_writes_the_results_folder(self, tmp_path, patched):
        res = series_run.run(_ini(tmp_path), output_dir=tmp_path / "out")
        folder = _folder(tmp_path / "out")
        assert isinstance(res, SeriesResults) and res.results_dir == folder
        for name in ("config.ini", "run.log", "results_long.csv", "results_wide.csv",
                     "fits.npz", "summary.txt"):
            assert (folder / name).is_file(), name
        assert res.summary == (folder / "summary.txt").read_text(encoding="utf-8")
        assert res.n_received == 3 and len(res.table.df)
        assert folder.name.startswith("run_")

    def test_save_false_writes_nothing(self, tmp_path, patched):
        res = series_run.run(_ini(tmp_path), output_dir=tmp_path / "out", save=False)
        assert not (tmp_path / "out").exists()
        assert res.results_dir is None and res.summary and len(res.table.df)
        assert list(res.column("SO2")[0]) == pytest.approx([1e15, 2e15, 3e15])

    def test_a_dict_config_runs(self, tmp_path, patched):
        raw = read_config(_ini(tmp_path))
        res = series_run.run(raw, save=False)
        assert res.n_received == 3

    def test_built_objects_are_refused(self, tmp_path, patched):
        built = build_from_raw(read_config(_ini(tmp_path)), base_dir=tmp_path)
        with pytest.raises(ConfigError, match="read_config"):
            series_run.run(built, save=False)

    def test_session_stops_and_writes_what_finished(self, tmp_path, patched):
        session = series_run.start_run(_ini(tmp_path), output_dir=tmp_path / "out")
        with session:
            for item in session:
                session.stop()
            res = session.finish()
        assert res.n_received == 1
        assert "stopped" in res.summary
        reopened = load_results(res.results_dir)
        assert reopened.spectrum_ids == res.spectrum_ids

    def test_log_is_released(self, tmp_path, patched):
        import logging
        before = list(logging.getLogger("plumeIR").handlers)
        series_run.run(_ini(tmp_path), output_dir=tmp_path / "out")
        assert logging.getLogger("plumeIR").handlers == before

    def test_parallel_update_params_fails_before_the_folder(self, tmp_path, patched):
        with pytest.raises(ConfigError, match="update_params"):
            series_run.run(_ini(tmp_path, retr="update_params : True"),
                           output_dir=tmp_path / "out", parallel=True)
        assert not (tmp_path / "out").exists()

    def test_parallel_inside_a_worker_names_the_guard(self, tmp_path, patched, monkeypatch):
        monkeypatch.setattr(series_run.multiprocessing, "parent_process", lambda: object())
        with pytest.raises(PlumeIRError, match="__main__"):
            series_run.run(_ini(tmp_path), output_dir=tmp_path / "out", parallel=True)
        assert not (tmp_path / "out").exists()


    def test_analyse_needs_save(self, tmp_path, patched):
        with pytest.raises(ConfigError, match="save"):
            series_run.run(_ini(tmp_path), save=False, analyse=True)

    def test_analysis_failure_keeps_the_folder(self, tmp_path, patched):
        """One gas cannot make a composition: the error comes after the files."""
        with pytest.raises(PlumeIRError, match="two species"):
            series_run.run(_ini(tmp_path), output_dir=tmp_path / "out", analyse=True)
        folder = _folder(tmp_path / "out")
        assert (folder / "summary.txt").is_file()
        assert load_results(folder).n_received == 3


class TestLoadResults:

    def test_reopens_without_its_input_files(self, tmp_path, patched):
        """Decision D3: nothing is recomputed, so the inputs need not exist."""
        res = series_run.run(_ini(tmp_path), output_dir=tmp_path / "out")
        shutil.rmtree(tmp_path / "data")
        raw = read_config(res.results_dir / "config.ini")
        with pytest.raises(ConfigError, match="not found"):
            build_from_raw(raw, base_dir=res.results_dir)
        reopened = load_results(res.results_dir)
        assert reopened.spectrum_ids == res.spectrum_ids
        assert reopened.archive is not None and reopened.summary == res.summary
        assert reopened.config["windows"][0].label == "FIT0"
        assert list(reopened.column("SO2")[0]) == list(res.column("SO2")[0])

    def test_not_a_results_folder(self, tmp_path):
        with pytest.raises(ResultsFolderError):
            load_results(tmp_path)
