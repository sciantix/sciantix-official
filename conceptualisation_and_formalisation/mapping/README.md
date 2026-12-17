# Mapping: from the SCIANTIX text files to the JSON-LD of the graph

The individuals (ABox) of the validation graph are not written by hand. The regression runner writes them, as JSON-LD, every time a case runs. Each key of these files is a compact IRI declared in the `@context`, so no key is dropped when the file is read as RDF.

## Code

| File | Role |
|---|---|
| `testing/core/generic_runner.py` | after each case, calls the export for the groups with a `dataset.toml`; once per group, writes the shared files |
| `testing/core/semantic/export.py` | the export: same graph structure for every dataset |
| `testing/core/semantic/dataset.py` | reads `validation/<group>/dataset.toml` (what changes between datasets) |
| `testing/core/semantic/preflight.py` | checks that a group has what the graph needs; writes nothing |
| `testing/core/semantic/variable_metadata_export.py` | variable catalog, parsed from the C++ source; written once per run, in `validation/metadata/variables/` |

Details of the tool, its commands and how to add a dataset: `testing/core/semantic/README.md`.

## What is written

Per case (`validation/<group>/<case>/`):

- `case_metadata.jsonld`: the validation record of the case. Case, input (history columns with their values, 25 settings with the models they refer to, initial-condition blocks with the key SCIANTIX reads them by), simulation, computed observation and computed value (last row of the output column times the scale, in exact decimal arithmetic), comparison, gold output, regression check.
- `output.jsonld`: the output node and its 34 columns, each with unit and catalog variable. The rows are not in the JSON-LD (D2).
- `input.json`, `output.json`: structured copies of the text files (not RDF).

Per dataset (`validation/<group>/metadata/`):

- `experimental/<dataset>_experimental_measurements.jsonld`: for each case and measured quantity, the observation (act), the measured value (result node, with its primary source) and the sample (feature of interest).
- `validation/<dataset>_validation.jsonld`: the shared part. Publication, roles of the catalog variables (variable of interest, influential parameters), validation matrix, validation domain, scientific computing tool with its models and solver, acceptance criterion, validation procedure and steps, MMS verification.

Code metadata, in `validation/metadata` and read by every dataset: variable catalog, model catalog, authoritative sources (CONNECT-NM ID4.6.2.1), JSON schemas.

Deviation, judgment, outcome and the ranges of the validation domain are not exported: the rules in `formalisation/rules/` derive them.

## Decisions (29/11/2026)

| # | Decision | Status |
|---|---|---|
| D1 | Namespaces of the prefixes that were not declared: `sciantix-variable:` = `https://w3id.org/nm-kos/sciantix/variable#`; `white-measurement:` = `https://w3id.org/nm-kos/sciantix/white-measurement#` (Baker: `baker-measurement:`, same base) | provisional, to confirm |
| D2 | The output rows are not in `output.jsonld` (they stay in `output.txt` and `output.json`): the JSON-LD describes the table, as in CSVW | to confirm |
| D3 | `case_metadata.jsonld` is the validation record of the case; `output.jsonld` describes output node and columns | applied |
| D4 | Shared part in `metadata/validation/<dataset>_validation.jsonld`. The TBox is kept once, in `formalisation/ontology/` (it was also copied in `validation/white/metadata/validation/`) | applied |
| D5 | Ramp type and "Separate effect", written by hand for case 4000-1 only and absent from the code, are not exported | to confirm |
| D6 | Labels of the variable catalog with `@en` | applied |

## Checks

- `bash testing/core/semantic/acceptance_test.sh`: the generic export rewrites the committed White JSON-LD byte for byte; CQ1–CQ5 give the same CSV; the TriG is the same dataset (blank nodes canonicalised by `compare_trig_ox.py`). Baker: pre-flight, export of the 9 cases, rules and CQ1–CQ5, 27 + 27 observations. Last run: 4/12/2026, passed (then with the links pinned to `796a4095`; since 17/12/2026 every link points to the last commit that changed what it shows, and no pinning is needed).
- Mapping of 29/11/2026 (White): 91 JSON-LD files, 0 dropped keys; 43 865 triples; 86 observations; all 2923 triples of the hand-written v0.6 ABox present, except the differences of D5 and D6; CQ1 equal to `parity_plot.py` (largest difference 1.1e-13 %).
- Mapping of 17/12/2026 (White, SCIANTIX 2.5, measured swelling times 2): 91 JSON-LD files; 47 446 triples (47 490 before the per-link commits, which dropped the 43 links to `output.txt` and the branch of the code); 86 observations; CQ1 equal to `parity_plot.py` (2 x measured, 100 x last row) within the 3 decimals of the CSV. The acceptance test above still pins `796a4095` (before 2.5 and the factor 2): its White comparison is expected to fail until the reference is moved.
