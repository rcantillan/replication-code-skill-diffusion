"""LLM ensemble domain classification, anchored to a generic ability/skill
taxonomy rather than to O*NET.

Domain here is the same two-way split used throughout the OOH track:
Socio_Cognitive vs. Physical_Sensory_Motor. The classifier sees only the
canonical construct label and up to three pre-2016 BLS example descriptions
-- recorded in the classification worksheet. It never sees O*NET's items,
O*NET's own classification
of those items, occupation status, prevalence, dyads, or outcomes.

The category definitions handed to the model are anchored to Fleishman's
Ability Requirements Taxonomy (Fleishman 1975; Fleishman & Reilly 1992) for
the ability side -- Cognitive vs. Physical/Psychomotor/Sensory abilities --
plus the generic Basic/Social/Complex-Problem-Solving skill categories used
across standardized occupational taxonomies for the skill side. O*NET's own
Abilities domain is itself one operationalization of Fleishman's taxonomy
(Peterson et al. 2001); citing Fleishman directly, instead of O*NET's
Content Model, keeps this classification's provenance independent of the
instrument it is compared against, while still resting on a citable rubric
rather than on researcher intuition alone.

Each of N_MODELS local Ollama models classifies every construct N_RUNS
times at temperature > 0 (repeated calls are genuinely stochastic draws,
not identical). A model's vote is the modal label across its own N_RUNS
draws; constructs on which a model's own draws split evenly are flagged,
not silently broken by draw order. The models' modal votes are then
combined by majority, exactly as in the existing 32_domain_consensus.csv
procedure, so this module's consensus output is a drop-in alternative input
to every downstream script that already reads that file.

Loop order is model-outer / construct-middle / run-inner, so each model is
loaded into Ollama once and stays resident for all of its calls rather than
being swapped in and out 100+ times. The raw-votes CSV is written
incrementally and the run is resumable: rerunning with the same --out-dir
skips (model, construct, run) triples already present on disk.
"""

from __future__ import annotations

import csv
import json
import re
import time
import urllib.error
import urllib.request
from collections import Counter
from pathlib import Path

from .io import read_csv, sha16, utc_stamp, write_csv, write_json

DEFAULT_HOST = "http://localhost:11434"
DEFAULT_MODELS = ("gemma3:12b", "mistral-nemo:12b", "qwen3:14b")
DEFAULT_RUNS = 10
DEFAULT_TEMPERATURE = 0.7
DOMAINS = ("Socio_Cognitive", "Physical_Sensory_Motor")

RUBRIC_SOURCE = (
    "Fleishman Ability Requirements Taxonomy (Fleishman 1975; Fleishman & "
    "Reilly 1992) plus generic Basic/Social/Complex-Problem-Solving "
    "occupational skill categories; not O*NET's Content Model or O*NET's "
    "own item-level classification of its 160 descriptors."
)

RUBRIC = """You are classifying a single occupational-requirement construct \
by functional domain. Use exactly one of these two values:

- Socio_Cognitive: verbal, reasoning, quantitative, memory and other \
cognitive abilities (Fleishman's Cognitive Abilities category), together \
with the basic, social, and complex-problem-solving skill categories used \
across standardized occupational taxonomies -- communication, judgement, \
learning, planning, organisation, creativity, interpersonal and \
persuasive capacities, emotional regulation.
- Physical_Sensory_Motor: strength, endurance, flexibility and \
coordination (Fleishman's Physical Abilities), control precision, manual \
dexterity and reaction time (Psychomotor Abilities), and visual, auditory, \
spatial and other perceptual detection or discrimination (Sensory/ \
Perceptual Abilities).

These two buckets come from Fleishman's generic Ability Requirements \
Taxonomy, not from any specific occupational database's own classification \
of its own items. Do not try to recall how any particular database (O*NET \
or otherwise) classifies this construct; classify it from the label and \
description alone, using only the rubric above.

Boundary rules:
1. Technical knowledge or reasoning about physical objects is \
Socio_Cognitive; operating through bodily, sensory, or motor performance \
is Physical_Sensory_Motor.
2. "Detail oriented" and concentration are Socio_Cognitive; visual acuity \
and hand-eye coordination are Physical_Sensory_Motor.
3. Communication, teamwork, empathy, persuasion, and leadership are \
Socio_Cognitive even when they appear in manual occupations.
4. Sensory vigilance or signal detection (watching gauges, dials, \
instruments, or one's surroundings to notice something) is \
Physical_Sensory_Motor when the defining content is perceptual detection, \
even when the description uses words like "aware" or "alert". It is \
Socio_Cognitive only when the defining content is evaluative judgement \
about what was detected, not the detection itself. Physical appearance \
attributes are Physical_Sensory_Motor.

Worked examples for rule 4, resolved by reading the BLS example text (not \
the label), so classification is calibrated consistently:
- `observation skills` ("Guards must be alert and aware of their \
surroundings, able to quickly recognize anything out of the ordinary") -- \
Physical_Sensory_Motor (detection, not judgement).
- `observational skills` ("recognize engine noises, read gauges... \
determine whether systems are working properly") -- Physical_Sensory_Motor, \
same pattern.
- `alertness` ("Machine operators must stay aware of their surroundings \
while operating machinery") -- Physical_Sensory_Motor (vigilance).
- `monitoring skills` ("watch over gauges and dials... assess data from \
sensors, gauges, and other instruments") -- Physical_Sensory_Motor (signal \
detection).
- `visual skills` ("must be able to see clearly what they are filming") -- \
Physical_Sensory_Motor (visual acuity).
- `photogenic` ("must be comfortable in front of a camera... capture the \
desired look") -- Physical_Sensory_Motor (appearance attribute).

Respond with strict JSON only, no other text, no markdown code fence, no \
reasoning before or after the JSON object: {"domain": "Socio_Cognitive" or \
"Physical_Sensory_Motor", "confidence": a number from 0 to 1, "reason": a \
one-sentence justification}."""


def _prompt(label: str, descriptions: list[str]) -> str:
    joined = "\n".join(f"- {d}" for d in descriptions if d and d.strip())
    return (f"{RUBRIC}\n\nConstruct label: {label}\n"
            f"Example descriptions (pre-2016 BLS text):\n{joined}\n\nJSON:")


_DOMAIN_KEYS = ("domain", "classification", "category", "label", "class")
_CONFIDENCE_KEYS = ("confidence", "certainty", "score")
_REASON_KEYS = ("reason", "justification", "explanation", "rationale")
_THINK_TAG_RE = re.compile(r"<think>.*?</think>", re.DOTALL | re.IGNORECASE)
_CODE_FENCE_RE = re.compile(r"```(?:json)?\s*(.*?)\s*```", re.DOTALL | re.IGNORECASE)
_FIRST_JSON_OBJECT_RE = re.compile(r"\{.*\}", re.DOTALL)


def _extract_json(text: str) -> dict | None:
    """Best-effort JSON extraction from a model response that may wrap the
    object in a <think> block, markdown fences, or surrounding prose --
    some local models ignore "no other text" instructions in practice."""
    candidates = [text]
    stripped_think = _THINK_TAG_RE.sub("", text).strip()
    if stripped_think != text:
        candidates.append(stripped_think)
    for source in list(candidates):
        fence = _CODE_FENCE_RE.search(source)
        if fence:
            candidates.append(fence.group(1))
    for source in list(candidates):
        match = _FIRST_JSON_OBJECT_RE.search(source)
        if match:
            candidates.append(match.group(0))
    for candidate in candidates:
        try:
            parsed = json.loads(candidate)
        except json.JSONDecodeError:
            continue
        if isinstance(parsed, dict):
            return parsed
    return None


def _first_present(parsed: dict, keys: tuple[str, ...]) -> str:
    for key in keys:
        if key in parsed and str(parsed[key]).strip():
            return str(parsed[key]).strip()
    return ""


def _normalize_domain(value: str) -> str:
    low = value.lower()
    if "physical" in low or "sensory" in low or "motor" in low:
        return "Physical_Sensory_Motor"
    if "cognitive" in low or "social" in low or "socio" in low:
        return "Socio_Cognitive"
    return value if value in DOMAINS else ""


def _call_ollama(model: str, prompt: str, host: str, temperature: float,
                  seed: int, timeout: float = 180) -> dict:
    request = urllib.request.Request(
        f"{host.rstrip('/')}/api/generate",
        data=json.dumps({
            "model": model, "prompt": prompt, "format": "json",
            "stream": False, "think": False,
            "options": {"temperature": temperature, "seed": seed},
        }).encode("utf-8"),
        headers={"Content-Type": "application/json"}, method="POST")
    try:
        with urllib.request.urlopen(request, timeout=timeout) as resp:
            payload = json.loads(resp.read().decode("utf-8"))
    except urllib.error.URLError as exc:
        raise SystemExit(
            f"No se alcanza Ollama en {host}: {exc}. Arrancalo con "
            f"`ollama serve` y confirma el modelo con `ollama pull {model}`."
        ) from exc
    raw_response = payload.get("response", "")
    parsed = _extract_json(raw_response) if raw_response else None
    if parsed is None:
        snippet = raw_response.strip().replace("\n", " ")[:180]
        return {"domain": "", "confidence": "",
                "reason": f"unparsed_response: {snippet}"}
    domain = _normalize_domain(_first_present(parsed, _DOMAIN_KEYS))
    if not domain:
        snippet = raw_response.strip().replace("\n", " ")[:180]
        return {"domain": "", "confidence": "",
                "reason": f"no_domain_key: {snippet}"}
    return {
        "domain": domain,
        "confidence": _first_present(parsed, _CONFIDENCE_KEYS),
        "reason": _first_present(parsed, _REASON_KEYS),
    }


def _mode(labels: list[str]) -> tuple[str, int, bool]:
    counts = Counter(l for l in labels if l in DOMAINS)
    if not counts:
        return "", 0, True
    top = counts.most_common()
    tied = len(top) > 1 and top[0][1] == top[1][1]
    return top[0][0], top[0][1], tied


def _load_completed(raw_path: Path) -> set[tuple[str, str, int]]:
    if not raw_path.exists():
        return set()
    done = set()
    with raw_path.open(encoding="utf-8") as fh:
        for row in csv.DictReader(fh):
            done.add((row["model"], row["canonical_label"], int(row["run"])))
    return done


def classify(worksheet_path: Path, out_dir: Path,
             models: tuple[str, ...] = DEFAULT_MODELS,
             n_runs: int = DEFAULT_RUNS,
             temperature: float = DEFAULT_TEMPERATURE,
             host: str = DEFAULT_HOST,
             base_seed: int = 20260901,
             sleep_s: float = 0.0,
             limit: int | None = None) -> dict:
    rows = read_csv(worksheet_path)
    if not rows:
        raise SystemExit(f"La hoja esta vacia: {worksheet_path}")
    if limit:
        rows = rows[:limit]

    out_dir.mkdir(parents=True, exist_ok=True)
    raw_path = out_dir / "31c_llm_ensemble_votes_raw.csv"
    fields = ["model", "canonical_label", "run", "domain", "confidence", "reason"]
    completed = _load_completed(raw_path)
    write_header = not raw_path.exists()
    total_calls = len(models) * len(rows) * n_runs
    done_calls = len(completed)
    if done_calls:
        print(f"  reanudando: {done_calls}/{total_calls} llamadas ya en disco")

    with raw_path.open("a", encoding="utf-8", newline="") as fh:
        writer = csv.DictWriter(fh, fieldnames=fields)
        if write_header:
            writer.writeheader()
        for midx, model in enumerate(models):
            for i, row in enumerate(rows):
                label = row["canonical_label"].strip()
                descriptions = [row.get(f"example_description_{k}", "")
                                 for k in (1, 2, 3)]
                prompt = _prompt(label, descriptions)
                for run in range(1, n_runs + 1):
                    if (model, label, run) in completed:
                        continue
                    seed = base_seed + midx * 1_000_000 + i * 1000 + run
                    result = _call_ollama(model, prompt, host, temperature, seed)
                    record = {"model": model, "canonical_label": label,
                              "run": run, **result}
                    writer.writerow(record)
                    fh.flush()
                    done_calls += 1
                    if sleep_s:
                        time.sleep(sleep_s)
                    if done_calls % 20 == 0:
                        print(f"  llamadas {done_calls}/{total_calls}", end="\r")
            print(f"\n  {model}: {len(rows)} constructos x {n_runs} corridas listos")
    print()

    raw = read_csv(raw_path)
    if limit:
        keep_labels = {r["canonical_label"].strip() for r in rows}
        raw = [r for r in raw if r["canonical_label"] in keep_labels]

    by_model_label: dict[tuple[str, str], list[str]] = {}
    for r in raw:
        by_model_label.setdefault(
            (r["model"], r["canonical_label"]), []).append(r["domain"])

    modes = []
    for (model, label), labels in sorted(by_model_label.items()):
        top, n_top, tied = _mode(labels)
        modes.append({
            "model": model, "canonical_label": label, "domain": top,
            "intra_model_agreement": round(n_top / len(labels), 3) if labels else 0,
            "n_runs_valid": sum(1 for l in labels if l in DOMAINS),
            "n_runs_total": len(labels),
            "tied": int(tied),
        })
    write_csv(out_dir / "31d_llm_ensemble_model_modes.csv", modes,
               ["model", "canonical_label", "domain", "intra_model_agreement",
                "n_runs_valid", "n_runs_total", "tied"])

    labels_all = sorted({m["canonical_label"] for m in modes})
    consensus = []
    for label in labels_all:
        votes = [m for m in modes if m["canonical_label"] == label]
        counts = Counter(v["domain"] for v in votes if v["domain"] in DOMAINS)
        n_coders = len(votes)
        cognitive = counts.get("Socio_Cognitive", 0)
        physical = counts.get("Physical_Sensory_Motor", 0)
        domain = ("Cognitive" if cognitive > physical else
                  "Physical" if physical > cognitive else "")
        mean_agreement = round(
            sum(v["intra_model_agreement"] for v in votes) / n_coders, 4)
        consensus.append({
            "canonical_label": label,
            "n_coders": n_coders,
            "cognitive_votes": cognitive,
            "physical_votes": physical,
            "domain": domain,
            "unanimous": int(cognitive == 0 or physical == 0),
            "requires_adjudication": int(domain == "" or cognitive == physical),
            "mean_intra_model_agreement": mean_agreement,
            "any_model_tied_internally": int(any(v["tied"] for v in votes)),
        })
    write_csv(out_dir / "32c_llm_ensemble_consensus.csv", consensus,
               ["canonical_label", "n_coders", "cognitive_votes", "physical_votes",
                "domain", "unanimous", "requires_adjudication",
                "mean_intra_model_agreement", "any_model_tied_internally"])

    meta = {
        "created_utc": utc_stamp(),
        "n_constructs": len(labels_all),
        "models": list(models),
        "n_runs_per_model": n_runs,
        "temperature": temperature,
        "allowed_domains": list(DOMAINS),
        "rubric_source": RUBRIC_SOURCE,
        "worksheet_sha256_16": sha16(worksheet_path),
        "blinding": "label and pre-2016 BLS descriptions only; no status, "
                     "prevalence, dyads, outcomes, or O*NET items/labels/"
                     "classification",
        "n_requires_adjudication": sum(c["requires_adjudication"] for c in consensus),
    }
    write_json(out_dir / "31e_llm_ensemble_meta.json", meta)
    (out_dir / "31f_llm_ensemble_rubric.txt").write_text(RUBRIC, encoding="utf-8")
    print(f"consenso: {sum(c['domain']=='Cognitive' for c in consensus)} Cognitive, "
          f"{sum(c['domain']=='Physical' for c in consensus)} Physical, "
          f"{meta['n_requires_adjudication']} requieren adjudicacion")
    return meta | {"consensus": consensus}
