"""### NEO4MAT - SCIANTIX-DIVA: configuration of a validation dataset.

A regression group (a folder ``validation/<group>``) is exported to the
validation graph when it has a ``dataset.toml``. The file holds only what
changes from one dataset to another: case folders, measured quantities
(output column, scale, unit, file of the measurements), sources, labels and
the provenance of the GitHub links. Everything else (node types, structure of
the graph, rules) is the same for all datasets and stays in ``export.py``.

The configuration is read with ``tomllib`` (Python standard library, 3.11+).
On Python 3.10 (used by the CI of the repository) a small reader of the
subset of TOML used by the dataset files takes its place (``_parse_toml``).
"""

import os
import re
try:
    import tomllib  # Python 3.11+
except ImportError:  # Python 3.10: see _parse_toml
    tomllib = None
import json
from dataclasses import dataclass, field
from typing import Dict, List, Optional

# validation/ (this file is testing/core/semantic/dataset.py)
VALIDATION_ROOT = os.path.abspath(os.path.join(os.path.dirname(__file__), "..", "..", "..", "validation"))
# Metadata that describe the code, not a dataset (variable catalog, model
# catalog, JSON schemas, authoritative sources): one copy for every group,
# in validation/metadata. A group keeps only its own metadata (measurements,
# validation layer) in validation/<group>/metadata.
CODE_METADATA = os.path.join(VALIDATION_ROOT, "metadata")
CONFIG_NAME = "dataset.toml"
# Overrides the commit of the GitHub links (e.g. to reproduce committed files).
REF_ENV = "SCIANTIX_EXPORT_REF"


@dataclass
class Observable:
    """One measured quantity of the dataset."""
    variable: str          # catalog variable (sciantix-variable:...)
    column: str            # header of the output.txt column
    scale: str             # computed value = last row of the column x scale
    unit: str              # unit of measured and computed value (compact IRI)
    file: str              # measurements file, relative to the group folder
    suffix: str = ""       # added to the IRIs when the dataset has more quantities
    label: str = ""        # added to the labels ("measured value, case X, <label>")
    scope_note: str = ""   # skos:scopeNote of the variable of interest
    measured_scale: str = "1"  # measured value = published value x measured_scale
    measured_note: str = ""    # why the published value is rescaled (required if != 1)


@dataclass
class Dataset:
    group: str
    root: str                          # validation/<group>
    case_prefix: str
    node_prefix: str
    slug: str
    title: str
    sources: List[str]
    publication_label: str
    matrix_source: str
    matrix_comment: str
    procedure_label: str
    comparison_description: str
    measurement_prefix: str
    measurement_namespace: str
    measurement_key: str               # "case_id" or a regex on the case folder name
    measurements_file: str             # JSON-LD written under metadata/experimental
    measurements_dataset: Dict[str, str]
    validation_file: str               # JSON-LD written under metadata/validation
    repository: str
    ref: str
    observables: List[Observable] = field(default_factory=list)
    criterion: Optional[Dict[str, str]] = None
    config_path: str = ""

    @property
    def publication(self) -> str:
        return self.sources[0]

    def short(self, case_id: str) -> str:
        return case_id.replace(self.case_prefix, "")

    def key_of(self, case_id: str) -> Optional[str]:
        """Key of the case in the measurements files."""
        if self.measurement_key == "case_id":
            return case_id
        match = re.search(self.measurement_key, case_id)
        return match.group(1) if match else None

    def case_dirs(self) -> List[str]:
        """Case folders of the group, sorted (same rule as the runner)."""
        out = []
        for name in sorted(os.listdir(self.root)):
            path = os.path.join(self.root, name)
            if name.startswith(self.case_prefix) and os.path.isdir(path):
                out.append(path)
        return out


def config_path(group: str) -> str:
    return os.path.join(VALIDATION_ROOT, group, CONFIG_NAME)


def has_config(group: str) -> bool:
    return os.path.isfile(config_path(group))


def load(group: str) -> Dataset:
    path = config_path(group)
    with open(path, "rb") as handle:
        c = tomllib.load(handle) if tomllib else _parse_toml(handle.read().decode("utf-8"))
    d, m, v, p = c["dataset"], c["measurements"], c["validation"], c["provenance"]
    observables = [
        Observable(
            variable=o["variable"], column=o["column"], scale=str(o.get("scale", "1")),
            unit=o["unit"], file=o["file"], suffix=o.get("suffix", ""),
            label=o.get("label", ""), scope_note=o.get("scope_note", ""),
            measured_scale=str(o.get("measured_scale", "1")),
            measured_note=o.get("measured_note", ""),
        )
        for o in c.get("observable", [])
    ]
    return Dataset(
        group=group,
        root=os.path.join(VALIDATION_ROOT, group),
        case_prefix=d["case_prefix"],
        node_prefix=d.get("node_prefix", ""),
        slug=d["slug"],
        title=d["title"],
        sources=list(d["sources"]),
        publication_label=d["publication_label"],
        matrix_source=d["matrix_source"],
        matrix_comment=d["matrix_comment"],
        procedure_label=d["procedure_label"],
        comparison_description=d["comparison_description"],
        measurement_prefix=m["prefix"],
        measurement_namespace=m["namespace"],
        measurement_key=m.get("key", "case_id"),
        measurements_file=m["output"],
        measurements_dataset={k: m[k] for k in ("label", "identifier", "description")},
        validation_file=v["output"],
        repository=p["repository"],
        ref=os.environ.get(REF_ENV) or p.get("ref", "HEAD"),
        observables=observables,
        criterion=c.get("criterion"),
        config_path=path,
    )


# ---------------------------------------------------------------------------
# Reader of the TOML subset used by the dataset files, for Python 3.10, where
# tomllib is not available. Supported: comments, [table], [[array of tables]],
# bare keys, basic "..." and literal '...' strings, arrays (also on several
# lines), integers, floats, true/false. On Python 3.11+ tomllib is used.
# ---------------------------------------------------------------------------

def _strip_comment(line: str) -> str:
    out, quote, i = [], None, 0
    while i < len(line):
        ch = line[i]
        if quote:
            out.append(ch)
            if quote == '"' and ch == "\\" and i + 1 < len(line):
                out.append(line[i + 1])
                i += 2
                continue
            if ch == quote:
                quote = None
        elif ch == "#":
            break
        else:
            if ch in "\"'":
                quote = ch
            out.append(ch)
        i += 1
    return "".join(out).strip()


def _split_top(text: str) -> List[str]:
    """Split the inside of an array at the commas outside strings and brackets."""
    parts, cur, quote, depth, i = [], [], None, 0, 0
    while i < len(text):
        ch = text[i]
        if quote:
            cur.append(ch)
            if quote == '"' and ch == "\\" and i + 1 < len(text):
                cur.append(text[i + 1])
                i += 2
                continue
            if ch == quote:
                quote = None
        elif ch in "\"'":
            quote = ch
            cur.append(ch)
        elif ch == "[":
            depth += 1
            cur.append(ch)
        elif ch == "]":
            depth -= 1
            cur.append(ch)
        elif ch == "," and depth == 0:
            parts.append("".join(cur))
            cur = []
        else:
            cur.append(ch)
        i += 1
    parts.append("".join(cur))
    return [p.strip() for p in parts if p.strip()]


def _toml_value(text: str):
    text = text.strip()
    if text.startswith('"'):
        return json.loads(text)
    if text.startswith("'"):
        return text[1:-1]
    if text.startswith("["):
        return [_toml_value(p) for p in _split_top(text[1:-1])]
    if text in ("true", "false"):
        return text == "true"
    try:
        return int(text)
    except ValueError:
        return float(text)


def _depth(text: str) -> int:
    """Open brackets outside strings at the end of text."""
    depth, quote = 0, None
    for ch in text:
        if quote:
            if ch == quote:
                quote = None
        elif ch in "\"'":
            quote = ch
        elif ch == "[":
            depth += 1
        elif ch == "]":
            depth -= 1
    return depth


def _parse_toml(source: str) -> dict:
    root: dict = {}
    current = root
    pending = ""
    for raw in source.splitlines():
        line = _strip_comment(raw)
        if pending:
            pending += " " + line
            if _depth(pending) > 0:
                continue
            line, pending = pending, ""
        if not line:
            continue
        if line.startswith("[["):
            current = {}
            root.setdefault(line[2:-2].strip(), []).append(current)
            continue
        if line.startswith("["):
            current = root.setdefault(line[1:-1].strip(), {})
            continue
        key, value = line.split("=", 1)
        if _depth(value) > 0:
            pending = line
            continue
        current[key.strip()] = _toml_value(value)
    return root
