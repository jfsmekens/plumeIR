"""
The example datasets: one measured series per geometry, for the example
configs (``examples/*.ini``) and the notebooks (``examples/notebooks/``).

The spectra are not in the package or its repository.  They are release
assets of a separate repository, :data:`DATA_REPO`, under CC BY 4.0, and
:func:`fetch_example_data` downloads one, checks its SHA-256 and unpacks it::

    from plumeIR.example_data import fetch_example_data

    fetch_example_data("layer", "data")      # -> data/2021-08-11

Each dataset unpacks to the folder the example configs name relative to the
repository root (``data_dir : ../data/2021-08-11`` in ``examples/layer.ini``),
so fetching into ``data`` at the root of a clone makes the examples run as
they are.  The command line wraps it: ``plumeIR example-data layer``.
"""

from __future__ import annotations

import hashlib
import logging
import shutil
import tempfile
import urllib.request
import zipfile
from dataclasses import dataclass
from pathlib import Path, PurePosixPath

from plumeIR.exceptions import PlumeIRError

logger = logging.getLogger(__name__)

#: GitHub repository holding the archives as release assets.
DATA_REPO = "jfsmekens/plumeIR-example-data"

#: Release (tag) of :data:`DATA_REPO` this version of plumeIR reads.
DATA_RELEASE = "v1"

#: Default parent folder, relative to the working directory: at the root of a
#: clone this is where the example configs look.
DEFAULT_FOLDER = "data"

_CHUNK = 1 << 20          # download and hash in 1 MiB pieces


class ExampleDataError(PlumeIRError):
    """An example dataset could not be downloaded, checked or unpacked."""


@dataclass(frozen=True)
class ExampleDataset:
    """
    One example dataset.

    Attributes
    ----------
    name : str
        Short name, also the geometry it illustrates.
    folder : str
        POSIX path it unpacks to, relative to the parent folder; every entry
        of the archive lies under it.
    archive : str
        File name of the release asset.
    sha256 : str
        SHA-256 of the archive.
    size : int
        Archive size in bytes.
    n_files : int
        Files in :attr:`folder` once unpacked (spectra, calibration files and
        a ``README.txt``).
    description : str
        One line: instrument, scene, date.
    config : str
        The example config that reads it, relative to the repository root.
    """

    name: str
    folder: str
    archive: str
    sha256: str
    size: int
    n_files: int
    description: str
    config: str

    @property
    def url(self) -> str:
        """Download address of the archive."""
        return (f"https://github.com/{DATA_REPO}/releases/download/"
                f"{DATA_RELEASE}/{self.archive}")


#: The datasets, by name, as in release :data:`DATA_RELEASE`: hashes, sizes
#: and file counts of its assets.
DATASETS: dict[str, ExampleDataset] = {
    d.name: d for d in (
        ExampleDataset(
            name="layer",
            folder="2021-08-11",
            archive="layer_2021-08-11.zip",
            sha256="4c7fe615c12dd775cf770ab2873343ffe1765c25471992560d70e936dfc6a414",
            size=25945518,
            n_files=420,
            description="MIDAC, plume in front of a lava source, "
                        "Fagradalsfjall, 2021-08-11: 418 spectra and a self spectrum",
            config="examples/layer.ini",
        ),
        ExampleDataset(
            name="emission",
            folder="2019-09-11",
            archive="emission_2019-09-11.zip",
            sha256="2db0ea98d6b6c321613e78a46dedb5c5346bcf300cd6e68c9a9718bc88a1a1bf",
            size=252860927,
            n_files=304,
            description="Bruker, plume against the sky, Stromboli, 2019-09-11: "
                        "300 spectra, two blackbody and one clear-sky spectrum",
            config="examples/emission.ini",
        ),
        ExampleDataset(
            name="solar",
            folder="2021-08-12/set2/sbm",
            archive="solar_2021-08-12_set2.zip",
            sha256="831fe4178798346e8531dab990e11c52cce594852b018d28469f302fc1c652b6",
            size=34332042,
            n_files=557,
            description="MIDAC, hand-tracked solar occultation, Geldingadalir "
                        "(Fagradalsfjall), 2021-08-12, set 2: 556 spectra",
            config="examples/solar.ini",
        ),
    )
}


def example_dataset(name: str) -> ExampleDataset:
    """
    Look up an example dataset by name.

    Raises
    ------
    ExampleDataError
        For an unknown name; the message lists the known ones.
    """
    try:
        return DATASETS[name]
    except KeyError:
        raise ExampleDataError(
            f"no example dataset {name!r}; there are {', '.join(DATASETS)}") from None


def fetch_example_data(name: str, folder: str | Path = DEFAULT_FOLDER) -> Path:
    """
    Download, check and unpack an example dataset, unless it is there already.

    Parameters
    ----------
    name : str
        A key of :data:`DATASETS`: ``'layer'``, ``'emission'`` or ``'solar'``.
    folder : str or Path
        Parent folder; the dataset unpacks to ``folder / dataset.folder``.
        Created if missing.

    Returns
    -------
    Path
        The dataset's folder, the ``data_dir`` of its example config.

    Raises
    ------
    ExampleDataError
        If the download fails, the archive's SHA-256 is not the expected one
        (nothing is unpacked then), or an entry would unpack outside the
        dataset's folder.

    Notes
    -----
    A dataset folder that exists and holds files is taken as fetched and
    returned untouched: delete it to fetch again.  The archive is unpacked
    beside the target and moved into place last, so an interrupted fetch
    leaves no partial dataset behind.
    """
    ds = example_dataset(name)
    parent = Path(folder).expanduser()
    target = parent / ds.folder
    if target.is_dir() and any(target.iterdir()):
        logger.info("Example dataset %r already present in %s", name, target)
        return target
    parent.mkdir(parents=True, exist_ok=True)
    with tempfile.TemporaryDirectory(dir=parent, prefix=".fetch_") as tmp:
        archive = Path(tmp) / ds.archive
        _download(ds, archive)
        _unpack(ds, archive, Path(tmp) / "unpacked")
        target.parent.mkdir(parents=True, exist_ok=True)
        if target.exists():                      # an empty folder
            target.rmdir()
        shutil.move(str(Path(tmp) / "unpacked" / ds.folder), str(target))
    n = sum(1 for p in target.rglob("*") if p.is_file())
    logger.info("✓ Example dataset %r: %d files in %s", name, n, target)
    return target


def _download(ds: ExampleDataset, dest: Path) -> None:
    """Stream the archive to ``dest`` and check its SHA-256."""
    logger.info("Downloading %s (%.0f MB) from %s", ds.archive, ds.size / 1e6, ds.url)
    sha = hashlib.sha256()
    done, next_report = 0, 0.25
    try:
        with urllib.request.urlopen(ds.url, timeout=60) as resp, dest.open("wb") as out:
            while chunk := resp.read(_CHUNK):
                out.write(chunk)
                sha.update(chunk)
                done += len(chunk)
                if ds.size and done / ds.size >= next_report:
                    logger.info("  %3.0f%%", 100 * done / ds.size)
                    next_report += 0.25
    except OSError as err:          # URLError and HTTPError are OSErrors
        raise ExampleDataError(f"could not download {ds.url}: {err}") from err
    if sha.hexdigest() != ds.sha256:
        raise ExampleDataError(
            f"{ds.archive}: SHA-256 {sha.hexdigest()} is not the expected "
            f"{ds.sha256}; the download is incomplete or the file was changed. "
            "Nothing was unpacked; try again")


def _unpack(ds: ExampleDataset, archive: Path, dest: Path) -> None:
    """Unpack ``archive`` into ``dest``, refusing entries outside the dataset."""
    root = PurePosixPath(ds.folder)
    try:
        with zipfile.ZipFile(archive) as zf:
            for entry in zf.namelist():
                path = PurePosixPath(entry)
                if path.is_absolute() or ".." in path.parts or root not in (path, *path.parents):
                    raise ExampleDataError(
                        f"{ds.archive}: entry {entry!r} lies outside {ds.folder}/")
            zf.extractall(dest)
    except zipfile.BadZipFile as err:
        raise ExampleDataError(f"{ds.archive} is not a valid zip file: {err}") from err
