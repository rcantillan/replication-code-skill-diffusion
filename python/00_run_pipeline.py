#!/usr/bin/env python3
"""Run the numbered analysis in order and resume completed stages."""
import argparse
import ast
import fcntl
import hashlib
import json
import os
from pathlib import Path
import re
import subprocess
import sys
from tempfile import TemporaryDirectory

ROOT = Path(__file__).resolve().parents[1]
STATE = ROOT / "output/.replication"
ARCHIVE = "replication-data-v28.zip"
RISK_SET_DIRS = {3: "ooh", 4: "ooh", 14: "ooh", 19: "ooh",
                 **dict.fromkeys(range(5, 12), "onet"), 18: "onet"}


def stage_paths():
    pattern = re.compile(r"(\d{2})_.+\.(R|py)")
    paths = [p for folder in ("R", "python") for p in (ROOT / folder).iterdir()
             if p.is_file() and pattern.fullmatch(p.name) and not p.name.startswith("00_")]
    paths.sort(key=lambda p: p.name)
    if [int(p.name[:2]) for p in paths] != list(range(1, 49)):
        raise ValueError("Expected one script per stage, numbered 01–48.")
    return paths


def environment():
    env = dict(os.environ, OPENBLAS_NUM_THREADS="1", OMP_NUM_THREADS="2",
               R_DATATABLE_NUM_THREADS="2", SI_FIT_THREADS="1", SI_SYSTEMS="ONET,OOH",
               SI_MODE="final", SI_REPS="1000", SI_SEED="20260924", STATUS_INTERNAL_UNITS="native",
               ONET_MIN_YEAR="2010", ONET_END_YEAR="2024", PYTHONDONTWRITEBYTECODE="1",
               MPLCONFIGDIR=str(ROOT / "output/.matplotlib"))
    for var in ("SI_OUTPUT_ROOT", "SI_BASELINE_CACHE", "SI_FIT_CACHE"):
        env.pop(var, None)
    return env


def check_software(env, parse_sources=False):
    subprocess.run([sys.executable, "-c", "import matplotlib, numpy, pandas"], env=env, check=True)
    r_preflight = ["Rscript", "--vanilla", "R/lib/preflight.R"]
    if parse_sources:
        r_preflight.append("--parse")
        for path in (ROOT / "python").rglob("*.py"):
            ast.parse(path.read_text(), filename=str(path))
    subprocess.run(r_preflight, cwd=ROOT, env=env, check=True)


def stage_spec(path, bundle, env):
    number = int(path.name[:2])
    cmd = (["Rscript", "--vanilla"] if path.suffix == ".R" else [sys.executable]) + [str(path)]
    cwd = ROOT / "analysis" / RISK_SET_DIRS[number] if number in RISK_SET_DIRS else ROOT
    retry = None
    if number == 1:
        cmd.append(str(bundle))
    if number in (15, 17):
        env = dict(env, SI_FIT_THREADS="2")
    if number == 26:
        cmd.extend(("--pdf-protocol", "--panels", "A,B", "--output", "output/sii_decomposition/pdf_protocol"))
    if number == 41:
        cmd.extend(("--years", "2010,2017,2024", "--seeds", "2", "--seed", "20261013"))
    if number == 43:
        cmd.extend(("--draws", "1000", "--threads", "2", "--glm-iter", "500"))
    if number in (44, 45):
        retry = ROOT / "output/inference_refresh" / ("covariance" if number == 44 else "positive_score")
        cmd.append(str(retry))
    return cmd, cwd, env, retry


def execute(path, bundle, env):
    done = STATE / f"{path.stem}.done"
    if done.is_file():
        return
    cmd, cwd, run_env, retry = stage_spec(path, bundle, env)
    if retry and retry.is_dir():
        counter = 1
        while retry.with_name(f"{retry.name}.interrupted.{counter}").exists():
            counter += 1
        retry.rename(retry.with_name(f"{retry.name}.interrupted.{counter}"))
    log = STATE / f"{path.stem}.log"
    print(f"{path.relative_to(ROOT)} [{log.relative_to(ROOT)}]", flush=True)
    with log.open("w") as handle:
        result = subprocess.run(cmd, cwd=cwd, env=run_env, stdout=handle, stderr=subprocess.STDOUT)
    if result.returncode:
        print("\n".join(log.read_text(errors="replace").splitlines()[-25:]), file=sys.stderr)
        raise SystemExit(f"Stage {path.stem} failed. See {log}.")
    done.touch()


def find_input(explicit):
    if explicit is not None:
        choices = [explicit.resolve()]
    else:
        choices = [ROOT / ARCHIVE, ROOT.parent / ARCHIVE]
    for path in choices:
        if path.is_file():
            return path
    raise SystemExit(f"Place {ARCHIVE} beside this repository or give its path with --input-bundle.")


def run_signature(paths):
    tracking = [*paths, Path(__file__), ROOT / "input_manifest.json", ROOT / "environment.yml",
                *(ROOT / "R/lib").rglob("*.R"), *(ROOT / "python/lib").rglob("*.py")]
    return {str(p.relative_to(ROOT)): hashlib.sha256(p.read_bytes()).hexdigest()
            for p in sorted(tracking)}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--input-bundle", type=Path)
    parser.add_argument("--check", action="store_true", help="Check software and numbered script discovery")
    parser.add_argument("--through", choices=("data", "main", "all"), default="all")
    args = parser.parse_args()
    paths = stage_paths()
    env = environment()
    if args.check:
        with TemporaryDirectory(prefix="replication-check-") as cache:
            check_software(dict(env, MPLCONFIGDIR=cache), parse_sources=True)
        print(f"Software available and all {len(paths)} numbered stages parsed.")
        return
    check_software(env)
    bundle = find_input(args.input_bundle)
    STATE.mkdir(parents=True, exist_ok=True)
    limit = {"data": 13, "main": 31, "all": 48}[args.through]
    with (STATE / "lock").open("w") as lock:
        try:
            fcntl.flock(lock, fcntl.LOCK_EX | fcntl.LOCK_NB)
        except BlockingIOError:
            raise SystemExit("An analysis is already running in this folder.")
        receipt = STATE / "source.json"
        current = run_signature(paths)
        with bundle.open("rb") as stream:
            current["input ZIP"] = hashlib.file_digest(stream, "sha256").hexdigest()
        if receipt.exists() and json.loads(receipt.read_text()) != current:
            raise SystemExit("Code or input manifest changed. Run from a fresh copy of the repository.")
        receipt.write_text(json.dumps(current, indent=2) + "\n")
        for path in paths[:limit]:
            execute(path, bundle, env)
    print(f"Completed stages 01–{limit}. See output/.")


if __name__ == "__main__":
    main()
