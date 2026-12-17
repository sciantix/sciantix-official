#!/usr/bin/env python3
"""### NEO4MAT - SCIANTIX-DIVA: pre-flight check of a validation dataset.

Checks, before the export, that a regression group has what the validation
graph needs, and writes a report with three states per item:

    OK         present and consistent
    MISSING    absent or inconsistent: the export would be incomplete or wrong
    DECIDE     present but to be decided or verified by a person

It reads files only; it writes nothing in the repository.

    python3 -m testing.core.semantic.preflight baker
    python3 -m testing.core.semantic.preflight white

Exit code: 0 if no item is MISSING, 1 otherwise.
"""

import glob
import os
import re
import sys
from collections import Counter
from typing import List

from testing.core.semantic import dataset as ds
from testing.core.semantic import export as ex

OK, MISSING, DECIDE = "OK", "MISSING", "DECIDE"
_REQUIRED = ["input_settings.txt", "input_history.txt", "input_initial_conditions.txt",
             "output.txt", "output_gold.txt"]


class Report:
    def __init__(self):
        self.items = []

    def add(self, state: str, item: str, detail: str = ""):
        self.items.append((state, item, detail))

    def print(self, title: str):
        print(f"Pre-flight: {title}\n")
        for state, item, detail in self.items:
            print(f"[{state:<7}] {item}" + (f"\n            {detail}" if detail else ""))
        n = Counter(s for s, _, _ in self.items)
        print(f"\n{n[OK]} OK, {n[MISSING]} MISSING, {n[DECIDE]} DECIDE")


def _cases(r: Report, d: ds.Dataset) -> List[str]:
    cases = d.case_dirs()
    if cases:
        r.add(OK, f"case folders: {len(cases)}",
              f"prefix '{d.case_prefix}': {', '.join(d.short(os.path.basename(c)) for c in cases)}")
    else:
        r.add(MISSING, "case folders", f"no folder validation/{d.group}/{d.case_prefix}*")
    return cases


def _files(r: Report, d: ds.Dataset, cases: List[str]):
    gaps = [f"{os.path.basename(c)}: {f}" for c in cases for f in _REQUIRED
            if not os.path.isfile(os.path.join(c, f)) or os.path.getsize(os.path.join(c, f)) == 0]
    if not gaps:
        r.add(OK, "input files, output.txt and output_gold.txt in every case")
    else:
        no_output = [g for g in gaps if g.endswith(": output.txt")]
        r.add(MISSING, f"files missing or empty: {len(gaps)}", "; ".join(gaps[:10])
              + (" ..." if len(gaps) > 10 else "")
              + ("\n            output.txt is written by the run: "
                 f"python3 -m testing.runner --{d.group}" if no_output else ""))


def _inputs(r: Report, cases: List[str]):
    settings, histories, blocks, problems = Counter(), [], Counter(), []
    unknown = set()
    for c in cases:
        name = os.path.basename(c)
        try:
            s = ex.parse_settings(os.path.join(c, "input_settings.txt"), "")
            settings[len(s)] += 1
            unknown |= {x["name"] for x in s if x["name"].startswith("setting_")}
            h = ex.parse_history(os.path.join(c, "input_history.txt"))
            bad = [i for i, row in enumerate(h) if len(row) != 4]
            if bad:
                problems.append(f"{name}: history rows without 4 values: {bad[:5]}")
            histories.append(len(h))
            ic = ex.parse_initial_conditions(os.path.join(c, "input_initial_conditions.txt"))
            blocks[tuple(b["description"] for b in ic)] += 1
        except (OSError, ValueError) as err:
            problems.append(f"{name}: {err}")
    if problems:
        r.add(MISSING, "input files readable", "; ".join(problems))
    if settings:
        state = OK if set(settings) == {25} else DECIDE
        r.add(state, "input_settings.txt: settings per case",
              ", ".join(f"{k} settings in {v} case(s)" for k, v in sorted(settings.items()))
              + (f"; lines without a setting name: {sorted(unknown)}" if unknown else ""))
    if histories:
        r.add(OK, "input_history.txt: 4 values per row",
              f"rows per case: {min(histories)} to {max(histories)}")
    if len(blocks) == 1:
        r.add(OK, f"input_initial_conditions.txt: {len(next(iter(blocks)))} blocks, same in every case")
    elif blocks:
        sets = sorted(blocks.items(), key=lambda kv: -kv[1])
        longest = max((k for k, _ in sets), key=len)
        detail = []
        for k, n in sets:
            absent = [b for b in longest if b not in k]
            detail.append(f"{len(k)} blocks in {n} case(s)"
                          + (f" (absent: {'; '.join(absent)})" if absent else ""))
        r.add(DECIDE, "input_initial_conditions.txt: the blocks differ between cases",
              "; ".join(detail) + "\n            an absent block is not written in the JSON-LD; "
              "SCIANTIX uses its default value (Cr content: 0, E. Cappellari 4/12/2026)")


def _catalogs(r: Report):
    path = os.path.join(ds.CODE_METADATA, "variables", "sciantix_variable_catalog.jsonld")
    r.add(OK if os.path.isfile(path) else MISSING, "variable catalog",
          os.path.relpath(path, ds.VALIDATION_ROOT)
          + ("" if os.path.isfile(path) else " (python3 -m testing.core.semantic.variable_metadata_export, or any run of a group with a dataset.toml)"))
    path = os.path.join(ds.CODE_METADATA, "models", "sciantix_physical_models.jsonld")
    r.add(OK if os.path.isfile(path) else MISSING, "model catalog", os.path.relpath(path, ds.VALIDATION_ROOT))


def _observables(r: Report, d: ds.Dataset, cases: List[str]):
    if not d.observables:
        r.add(MISSING, "measured quantities", f"no [[observable]] in {ds.CONFIG_NAME}")
        return
    label_map = ex.load_variable_label_map()
    variables = set(label_map.values())
    with_output = [c for c in cases if os.path.isfile(os.path.join(c, "output.txt"))]
    header = ex.load_output_tsv(os.path.join(with_output[0], "output.txt"))[0] if with_output else []
    columns = ex.build_columns(header, label_map)
    for o in d.observables:
        name = o.variable.split(":")[-1]
        # catalog variable and output column
        if o.variable not in variables:
            r.add(MISSING, f"{name}: variable in the catalog", o.variable)
        else:
            r.add(OK, f"{name}: variable in the catalog", o.variable)
        col = next((c for c in columns if c["name"].strip() == o.column.strip()), None)
        if not header:
            r.add(MISSING, f"{name}: output column", "no output.txt to read the header from")
        elif col is None:
            r.add(MISSING, f"{name}: output column", f"'{o.column}' not in the header of output.txt")
        elif col.get("catalogVariable") != o.variable:
            r.add(MISSING, f"{name}: output column -> catalog variable",
                  f"column {col['index']} '{o.column}' refers to {col.get('catalogVariable', 'nothing')}")
        else:
            r.add(OK, f"{name}: output column {col['index']} '{o.column}', scale x {o.scale}, unit {o.unit}",
                  f"unit of the column: '{col['unit']}'")
        # measurements
        path = os.path.join(d.root, o.file)
        if not os.path.isfile(path):
            r.add(MISSING, f"{name}: measurements file", f"{o.file} not found")
            continue
        try:
            table = ex.load_measurements(d, o)
        except ValueError as err:
            r.add(MISSING, f"{name}: measurements file", f"{o.file}: {err}")
            continue
        bad = [k for k, v in table.items() if not re.match(r"^[+-]?(\d+\.?\d*|\.\d+)([eE][+-]?\d+)?$", v)]
        no_value = [os.path.basename(c) for c in cases
                    if ex.measured_text(d, o, os.path.basename(c), table) is None]
        used = {d.key_of(os.path.basename(c)) for c in cases}
        extra = [k for k in table if k not in used
                 and not any(_num_eq(k, u) for u in used if u is not None)]
        if bad:
            r.add(MISSING, f"{name}: measured values numeric", f"{o.file}: keys {bad}")
        if o.measured_scale.strip() not in ("1", "1.0"):
            if o.measured_note.strip():
                r.add(OK, f"{name}: measured value = published x {o.measured_scale}", o.measured_note)
            else:
                r.add(MISSING, f"{name}: measured_note",
                      f"measured_scale = {o.measured_scale} without the reason (measured_note)")
        if no_value:
            r.add(MISSING, f"{name}: a measured value for every case",
                  f"{len(no_value)} case(s) without value in {o.file}: {', '.join(no_value[:10])}")
        else:
            r.add(OK, f"{name}: a measured value for every case",
                  f"{o.file}, key: {'case folder' if d.measurement_key == 'case_id' else d.measurement_key}")
        if extra:
            r.add(DECIDE, f"{name}: values without a case folder", f"{o.file}: {extra}")


def _num_eq(a, b) -> bool:
    try:
        return float(a) == float(b)
    except (TypeError, ValueError):
        return False


def _sources(r: Report, d: ds.Dataset):
    if not d.sources:
        r.add(MISSING, "publication (source of the measured values)", f"no 'sources' in {ds.CONFIG_NAME}")
        return
    pub = d.publication
    r.add(OK if pub.startswith("https://doi.org/") else DECIDE, "publication with DOI", pub)
    texts = ""
    for f in glob.glob(os.path.join(ds.CODE_METADATA, "sources", "*.jsonld")):
        with open(f, "r", encoding="utf-8") as handle:
            texts += handle.read()
    if pub in texts or pub.replace("https://doi.org/", "") in texts:
        r.add(OK, "publication in the authoritative sources (ID4.6.2.1)")
    else:
        r.add(MISSING, "publication in the authoritative sources (ID4.6.2.1)",
              f"{pub} is not in validation/metadata/sources/*.jsonld")
    with open(d.config_path, "r", encoding="utf-8") as handle:
        if "to verify" in handle.read().lower():
            r.add(DECIDE, f"{ds.CONFIG_NAME} marks a source 'to verify'",
                  os.path.relpath(d.config_path, os.path.dirname(ds.VALIDATION_ROOT)))


def _uncertainty(r: Report, d: ds.Dataset):
    r.add(DECIDE, "uncertainty of the measured values",
          "not exported: the measured values have no uncertainty in the graph "
          "(for the error bars of the parity plot it has to come from the publication)")


def _criterion(r: Report, d: ds.Dataset):
    if d.criterion:
        k = d.criterion
        r.add(OK, f"acceptance criterion: {k['label']}", f"{k['min']} % <= D <= {k['max']} %")
    else:
        r.add(MISSING, "acceptance criterion",
              f"no [criterion] in {ds.CONFIG_NAME}: comparisons are exported, judgments are not generated")


def _provenance(r: Report, d: ds.Dataset):
    e = ex._Export(d)
    if e.fixed_ref():
        r.add(OK, "commit of the GitHub links", f"fixed for every link: {e.fixed_ref()}")
    else:
        r.add(OK, "commit of the GitHub links",
              "per link, the last commit that changed what it shows; code at "
              f"{d.repository}/tree/{e.ref() or '(not in git)'} (SCIANTIX {ex._SCIANTIX_VERSION})")
    dirty = [p for p in e.group_sources()
             if ex._uncommitted((p,))]
    if dirty:
        r.add(MISSING, "sources committed",
              "uncommitted changes in " + ", ".join(dirty)
              + "\n            commit them, then export: their links point to the last commit")
    never = [os.path.relpath(c, ex.REPO_ROOT) for c in
             (os.path.join(d.root, n) for n in [os.path.basename(d.config_path)] + [o.file for o in d.observables])
             if ex._last_commit((os.path.relpath(c, ex.REPO_ROOT),)) is None]
    if never:
        r.add(MISSING, "sources committed", "never committed (no link): " + ", ".join(never))


def run(group: str) -> int:
    r = Report()
    if not ds.has_config(group):
        r.add(MISSING, ds.CONFIG_NAME, f"validation/{group}/{ds.CONFIG_NAME} not found")
        r.print(group)
        return 1
    d = ds.load(group)
    r.add(OK, ds.CONFIG_NAME, os.path.relpath(d.config_path, os.path.dirname(ds.VALIDATION_ROOT)))
    cases = _cases(r, d)
    _files(r, d, cases)
    _inputs(r, cases)
    _catalogs(r)
    _observables(r, d, cases)
    _sources(r, d)
    _uncertainty(r, d)
    _criterion(r, d)
    _provenance(r, d)
    r.print(f"validation/{group}")
    return 1 if any(s == MISSING for s, _, _ in r.items) else 0


def main(argv=None) -> int:
    argv = sys.argv[1:] if argv is None else argv
    if len(argv) != 1:
        print(__doc__)
        return 2
    return run(argv[0])


if __name__ == "__main__":
    raise SystemExit(main())
