"""Shared input, output and identifier helpers."""

from __future__ import annotations

import csv
import hashlib
import json
import re
from datetime import datetime, timezone
from pathlib import Path
from typing import Any, Iterable, Sequence


def join_key(profile_id: str) -> str:
    """Normalise a profile identifier so sources with different conventions join.

    The label panel derives its identifier from an archived filename and uses
    underscores; the editorial-version audit uses the URL path, with slashes and
    hyphens. Both denote the same profile. Callers must verify that the join
    actually matched: a silent mismatch leaves downstream gating inert while
    appearing to run.
    """
    return re.sub(r"[^a-z0-9]+", "_", profile_id.lower()).strip("_")


def label_key(raw: str) -> str:
    """Normalise an editorial label to a comparison key.

    Spelling and hyphenation drift across editions. Treating those variants as
    different constructs would fabricate adoption and abandonment events at the
    moment a style guide changed.
    """
    key = raw.lower().rstrip(".").strip()
    key = re.sub(r"[^a-z0-9 ]", " ", key)
    return re.sub(r"\s+", " ", key).strip()


def read_csv(path: Path) -> list[dict[str, str]]:
    with path.open(encoding="utf-8-sig", newline="") as fh:
        return list(csv.DictReader(fh))


def write_csv(path: Path, rows: Sequence[dict[str, Any]],
              fieldnames: Iterable[str] | None = None) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    fields = list(fieldnames) if fieldnames else list(rows[0].keys())
    with path.open("w", encoding="utf-8", newline="") as fh:
        writer = csv.DictWriter(fh, fieldnames=fields, extrasaction="ignore")
        writer.writeheader()
        writer.writerows(rows)


def write_json(path: Path, payload: dict[str, Any]) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(json.dumps(payload, indent=2, ensure_ascii=False) + "\n",
                    encoding="utf-8")


def sha16(path: Path) -> str:
    return hashlib.sha256(path.read_bytes()).hexdigest()[:16]


def utc_stamp() -> str:
    return datetime.now(timezone.utc).strftime("%Y-%m-%dT%H:%M:%SZ")


def require_join(left: set, right: set, what: str, floor: float = 0.90) -> float:
    """Abort when two sources fail to join.

    Every stage that merges two files verifies its own join. A gate that cannot
    find its key switches itself off without raising, which is the failure mode
    most likely to survive review unnoticed.
    """
    if not left:
        raise SystemExit(f"{what}: el lado izquierdo esta vacio")
    share = len(left & right) / len(left)
    if share < floor:
        raise SystemExit(
            f"{what}: la union cubre {share:.1%} de las claves, por debajo del "
            f"{floor:.0%} exigido. Un cruce que no encuentra su clave se "
            f"desactiva en silencio.")
    return share
