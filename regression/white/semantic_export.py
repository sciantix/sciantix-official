#!/usr/bin/env python3
"""### NEO4MAT - SCIANTIX-DIVA: White case semantic export utilities.

Since the dataset-export tool, the export is generic
(``regression/core/semantic/export.py``) and what is specific to White is in
``regression/white/dataset.toml``. This module keeps the functions that the
runner and other scripts call, with the same names and outputs.
"""

import os
from typing import Tuple

from regression.core.semantic import dataset as _ds
from regression.core.semantic import export as _export
from regression.white.variable_metadata_export import export_variable_catalog

_GROUP = "white"


def _white():
    return _ds.load(_GROUP)


def export_white_experimental_measurements(white_root: str = None) -> str:
    """Write metadata/experimental/white_experimental_measurements.jsonld."""
    return _export.export_measurements(_white())


def export_white_case_semantic_outputs(case_dir: str) -> Tuple[str, str, str, str]:
    """Write input.json, output.json, output.jsonld, case_metadata.jsonld of one case."""
    return _export.export_case(_white(), case_dir)


def export_white_validation_layer(white_root: str = None) -> str:
    """Write metadata/validation/white_validation.jsonld (shared part)."""
    return _export.export_validation_layer(_white())


def main() -> int:
    """Regenerate all White semantic exports and print the case count."""
    white_root = os.path.dirname(__file__)
    d = _white()
    _export.export_measurements(d)
    export_variable_catalog(white_root)
    _export.export_validation_layer(d)
    exported = 0
    for case_dir in d.case_dirs():
        if os.path.isfile(os.path.join(case_dir, "output.txt")):
            _export.export_case(d, case_dir)
            exported += 1
    print(f"Exported machine-readable files for {exported} White case(s).")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
