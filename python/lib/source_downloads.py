"""Read frozen source lists and verify downloads for the acquisition scripts."""
import csv
import hashlib
from io import StringIO
import json
from pathlib import Path
import shutil
from tempfile import NamedTemporaryFile
from urllib.request import Request, urlopen
from zipfile import ZipFile

ROOT = Path(__file__).resolve().parents[2]


def checksum(path):
    with path.open("rb") as stream:
        return hashlib.file_digest(stream, "sha256").hexdigest()


def source_list(name, bundle):
    member = f"data/reference/{name}"
    with ZipFile(bundle) as archive:
        content = archive.read(member)
    expected = json.loads((ROOT / "input_manifest.json").read_text())[member]
    if hashlib.sha256(content).hexdigest() != expected:
        raise ValueError(f"Source list has a different checksum: {member}")
    return list(csv.DictReader(StringIO(content.decode("utf-8-sig"), newline="")))


def acquire(url, destination, expected, *, allow_download=True, try_trailing_newline=False):
    """Use a verified cached file or download and verify a new copy."""
    if destination.exists():
        if checksum(destination) != expected:
            raise ValueError(f"Cached file differs from the data deposit: {destination}")
        return False
    if not allow_download:
        raise FileNotFoundError(f"Cached file not found: {destination}")
    destination.parent.mkdir(parents=True, exist_ok=True)
    temporary = None
    try:
        request = Request(url, headers={"User-Agent": "OccupationalSkillReplication/1.0"})
        with NamedTemporaryFile(dir=destination.parent, suffix=".part", delete=False) as out:
            temporary = Path(out.name)
            with urlopen(request, timeout=120) as response:
                shutil.copyfileobj(response, out)
        actual = checksum(temporary)
        if actual != expected and try_trailing_newline:
            # The original R scraper saved each HTTP body with writeLines().
            with temporary.open("ab") as out:
                out.write(b"\n")
            actual = checksum(temporary)
        if actual != expected:
            raise ValueError(f"Downloaded bytes differ from the data deposit: {url}")
        temporary.replace(destination)
    finally:
        if temporary is not None:
            temporary.unlink(missing_ok=True)
    return True
