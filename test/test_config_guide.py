"""
The worked examples in docs/CONFIG_GUIDE.md must be valid configs, and must be
the shipped examples (examples/*.ini) word for word: the guide shows the files
themselves, so neither can drift (2026-11-18, when the examples stopped being
generated).

Each example is the fenced block under a "### 9.x" heading.  It is written to a
temporary folder with ``data_dir`` pointed there, then read and validated by
plumeIR's own parser and builder, so the guide cannot drift from the code.
The emission and solar examples name an RFM profile and are skipped where
RFM's atm folder does not hold it.
"""

from __future__ import annotations

import re
from pathlib import Path

import pytest

from plumeIR.config.builder import build_from_raw
from plumeIR.config.parser import read_config

GUIDE = Path(__file__).resolve().parent.parent / "docs" / "CONFIG_GUIDE.md"
EXAMPLES = GUIDE.parent.parent / "examples"


def _examples() -> dict[str, str]:
    """``{'9.1 Layer': text, ...}`` from the guide's section 9."""
    text = GUIDE.read_text(encoding="utf-8")
    found = re.findall(r"^### (9\.\d [^\n]+)\n.*?```\n(.*?)```", text,
                       flags=re.S | re.M)
    return {title.strip(): body for title, body in found}


def test_guide_has_every_example():
    assert set(_examples()) == {"9.1 Layer", "9.2 Emission", "9.3 Solar"}


@pytest.mark.parametrize("title, name", [("9.1 Layer", "layer"),
                                         ("9.2 Emission", "emission"),
                                         ("9.3 Solar", "solar")])
def test_guide_example_is_the_shipped_file(title, name):
    shipped = (EXAMPLES / f"{name}.ini").read_text(encoding="utf-8")
    assert _examples()[title].rstrip("\n") == shipped.rstrip("\n")


@pytest.mark.parametrize("title", ["9.1 Layer", "9.2 Emission", "9.3 Solar"])
def test_guide_example_builds(tmp_path, title):
    body = _examples()[title]
    body = re.sub(r"^data_dir\s*:.*$", f"data_dir : {tmp_path}", body, flags=re.M)
    profile = re.search(r"^atm_path\s*:\s*(\S+)", body, flags=re.M)
    if profile:
        from plumeIR.config.paths import rfm_atm_dir
        atm = rfm_atm_dir()
        if atm is None or not (atm / profile.group(1)).is_file():
            pytest.skip(f"RFM atm folder with {profile.group(1)} not configured")
    path = tmp_path / "example.ini"
    path.write_text(body, encoding="utf-8")
    cfg = build_from_raw(read_config(path), base_dir=tmp_path)
    assert cfg["windows"], "no active windows"
    targets = {t for w in cfg["windows"] for t in w.targets}
    assert targets, "no targets"
