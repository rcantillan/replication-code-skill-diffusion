"""Parse the BLS-authored ``Important Qualities`` section.

The archived OOH uses several generations of markup.  Extraction therefore
follows the HTML structure and visible text instead of assuming one exact
nesting of ``strong`` and ``em`` tags.  Every eligible page receives an audit
row and a section-specific content hash used by the editorial-version gate.
"""

from __future__ import annotations

import hashlib
import re
from collections import Counter, defaultdict
from html.parser import HTMLParser
from pathlib import Path

from .io import label_key, write_csv, write_json

FNAME = re.compile(r"(.+)_(\d{4})_(\d{14})\.html$")
NON_PROFILE = {"how_to_find_a_job_home"}
HEADING_TAGS = {"h1", "h2", "h3"}
STYLE_TAGS = {"strong", "b", "em", "i"}


def normalise(value: str) -> str:
    return re.sub(r"\s+", " ", value.replace("\xa0", " ")).strip()


class QualitiesParser(HTMLParser):
    """Collect styled label/plain-description pairs below the target heading."""

    def __init__(self) -> None:
        super().__init__(convert_charrefs=True)
        self.heading_tag: str | None = None
        self.heading_text: list[str] = []
        self.in_target = False
        self.found_heading = False
        self.in_paragraph = False
        self.style_depth = 0
        self.ignored_depth = 0
        self.parts: list[tuple[str, bool]] = []
        self.pairs: list[tuple[str, str]] = []

    def handle_starttag(self, tag: str, attrs) -> None:
        tag = tag.lower()
        if tag in {"script", "style"}:
            self.ignored_depth += 1
            return
        if self.ignored_depth:
            return
        if tag in HEADING_TAGS:
            if self.in_target:
                self.in_target = False
            self.heading_tag = tag
            self.heading_text = []
            return
        if tag == "p" and self.in_target:
            self.in_paragraph = True
            self.parts = []
            self.style_depth = 0
            return
        if self.in_paragraph and tag in STYLE_TAGS:
            self.style_depth += 1
        if self.in_paragraph and tag == "br":
            self.parts.append((" ", self.style_depth > 0))

    def handle_endtag(self, tag: str) -> None:
        tag = tag.lower()
        if tag in {"script", "style"}:
            self.ignored_depth = max(0, self.ignored_depth - 1)
            return
        if self.ignored_depth:
            return
        if self.in_paragraph and tag in STYLE_TAGS:
            self.style_depth = max(0, self.style_depth - 1)
            return
        if tag == "p" and self.in_paragraph:
            pair = self._paragraph_pair()
            if pair:
                self.pairs.append(pair)
            self.in_paragraph = False
            self.parts = []
            return
        if self.heading_tag == tag:
            heading = normalise("".join(self.heading_text)).lower().rstrip(":")
            if heading == "important qualities":
                self.in_target = True
                self.found_heading = True
            self.heading_tag = None
            self.heading_text = []

    def handle_data(self, data: str) -> None:
        if self.ignored_depth:
            return
        if self.heading_tag:
            self.heading_text.append(data)
        elif self.in_paragraph:
            self.parts.append((data, self.style_depth > 0))

    def _paragraph_pair(self) -> tuple[str, str] | None:
        label_parts: list[str] = []
        desc_parts: list[str] = []
        label_started = False
        description_started = False
        for value, styled in self.parts:
            if not value:
                continue
            substantive = bool(re.search(r"[A-Za-z0-9]", value))
            if not label_started and not substantive:
                continue
            if not label_started:
                if not styled:
                    return None
                label_started = True
            if not description_started and (styled or not substantive):
                label_parts.append(value)
            else:
                description_started = True
                desc_parts.append(value)
        label = normalise("".join(label_parts)).strip(" .:;\n\t")
        description = normalise("".join(desc_parts))
        if not label or not description or len(label) >= 80:
            return None
        return label, description


def parse_page(source: str) -> tuple[list[tuple[str, str]], bool]:
    parser = QualitiesParser()
    parser.feed(source)
    parser.close()
    return parser.pairs, parser.found_heading


def section_hash(pairs: list[tuple[str, str]]) -> str:
    payload = "\n".join(
        f"{label_key(label)}\t{normalise(description).lower()}"
        for label, description in pairs
    )
    return hashlib.sha256(payload.encode("utf-8")).hexdigest()[:16]


def run(html_dir: Path, out_dir: Path, min_coverage: float = 0.98) -> dict:
    rows, audit = [], []
    n_by_year, ok_by_year = Counter(), Counter()
    for path in sorted(html_dir.glob("*.html")):
        match = FNAME.match(path.name)
        if not match:
            continue
        profile, year, stamp = match.group(1), int(match.group(2)), match.group(3)
        if profile in NON_PROFILE:
            continue
        pairs, found_heading = parse_page(
            path.read_text(encoding="utf-8", errors="ignore")
        )
        n_by_year[year] += 1
        parsed = bool(pairs)
        ok_by_year[year] += int(parsed)
        audit.append({
            "profile_id": profile, "year": year, "archive_stamp": stamp,
            "found_heading": int(found_heading), "parsed": int(parsed),
            "n_pairs": len(pairs),
            "important_qualities_hash": section_hash(pairs) if pairs else "",
            "filename": path.name,
        })
        for order, (label, description) in enumerate(pairs, start=1):
            rows.append({
                "profile_id": profile, "year": year, "archive_stamp": stamp,
                "label_order": order, "label_raw": label,
                "label_key": label_key(label), "description": description,
                "description_words": len(description.split()),
            })

    if not rows:
        raise SystemExit(f"No se extrajeron pares desde {html_dir}")
    write_csv(out_dir / "00_page_parse_status.csv", audit)
    failures = [row for row in audit if not row["parsed"]]
    write_csv(
        out_dir / "00_parse_failures.csv", failures,
        ["profile_id", "year", "archive_stamp", "found_heading", "parsed",
         "n_pairs", "important_qualities_hash", "filename"],
    )
    write_csv(out_dir / "01_quality_label_pairs.csv", rows)

    panel = sorted({(r["profile_id"], r["year"], r["label_key"]) for r in rows})
    write_csv(out_dir / "02_profile_label_year_panel.csv", [
        {"profile_id": p, "year": y, "label_key": label, "present": 1}
        for p, y, label in panel
    ])

    by_label = defaultdict(list)
    for row in rows:
        by_label[row["label_key"]].append(row)
    vocab = []
    for label, group in sorted(by_label.items(), key=lambda item: -len(item[1])):
        years = [g["year"] for g in group]
        vocab.append({
            "label_key": label, "n_pairs": len(group),
            "n_profiles": len({g["profile_id"] for g in group}),
            "n_years": len(set(years)),
            "n_distinct_descriptions": len({g["description"] for g in group}),
            "first_year": min(years), "last_year": max(years),
        })
    write_csv(out_dir / "03_label_vocabulary.csv", vocab)

    coverage = [
        {"year": year, "n_pages": n_by_year[year], "n_parsed": ok_by_year[year],
         "n_failed": n_by_year[year] - ok_by_year[year],
         "coverage": round(ok_by_year[year] / n_by_year[year], 4)}
        for year in sorted(n_by_year)
    ]
    write_csv(out_dir / "04_coverage_by_year.csv", coverage)
    duplicates = Counter(
        (r["profile_id"], r["year"], r["label_key"]) for r in rows
    )
    duplicate_rows = [
        {"profile_id": p, "year": y, "label_key": label, "n": n}
        for (p, y, label), n in duplicates.items() if n > 1
    ]
    write_csv(
        out_dir / "04_duplicate_labels.csv", duplicate_rows,
        ["profile_id", "year", "label_key", "n"],
    )

    summary = {
        "n_pages": len(audit), "n_pages_parsed": sum(ok_by_year.values()),
        "n_pages_failed": len(failures), "n_pairs": len(rows),
        "n_profiles": len({r["profile_id"] for r in rows}),
        "n_labels": len(by_label),
        "n_descriptions": len({r["description"] for r in rows}),
        "n_duplicate_profile_year_labels": len(duplicate_rows),
        "coverage_by_year": {c["year"]: c["coverage"] for c in coverage},
    }
    write_json(out_dir / "05_parse_meta.json", summary)
    weak = [c["year"] for c in coverage if c["coverage"] < min_coverage]
    if weak:
        raise SystemExit(
            f"Cobertura por debajo de {min_coverage:.0%} en {weak}; revise "
            f"{out_dir / '00_parse_failures.csv'}"
        )
    return summary
