# Semantic export of validation datasets

Turns a SCIANTIX regression group (`validation/<group>`) into the JSON-LD of the validation graph (mapping v0.6), the same files that the White `semantic_export.py` of mapping v0.6 wrote. What changes from one dataset to another is in `validation/<group>/dataset.toml`; the structure of the graph is in `export.py` and is the same for all datasets.

## Files

| File | Role |
|---|---|
| `dataset.py` | reads `dataset.toml` (Python `tomllib` on 3.11+; on 3.10, used by the CI, a built-in reader of the same TOML subset; no extra package) |
| `export.py` | writes, per case, `input.json`, `output.json`, `output.jsonld`, `case_metadata.jsonld`; per dataset, `metadata/experimental/<measurements>.jsonld` and `metadata/validation/<validation>.jsonld` |
| `preflight.py` | checks that a group has what the graph needs; writes nothing |
| `variable_metadata_export.py` | the variable catalog, parsed from the C++ source (standard build), written to `validation/metadata/variables/`; `python3 -m testing.core.semantic.variable_metadata_export` |
| `acceptance_test.sh` | White unchanged, Baker exported and queried |
| `compare_trig_ox.py` | compares two TriG files as datasets (blank nodes canonicalised), used by `acceptance_test.sh` |
| `../../white/dataset.toml`, `../../baker/dataset.toml` | the two configured datasets |

`testing/core/generic_runner.py` exports every group that has a `dataset.toml` (before: White only), and writes the variable catalog once per run. `run_cq_all_cases.py` takes `--group <name>`; without it, it works on White as before.

## Commands (from the repository root)

```bash
python3 -m testing.core.semantic.preflight baker      # report: OK / MISSING / DECIDE
python3 -m testing.core.semantic.export baker         # JSON-LD from the txt files, no SCIANTIX run
python3 -m testing.runner --baker                     # run + compare + export, as for White
(cd conceptualisation_and_formalisation/formalisation && python3 scripts/run_cq_all_cases.py)   # every dataset; --group baker for one
bash testing/core/semantic/acceptance_test.sh
```

GitHub links (`prov:atLocation`): every link points to the commit that last changed what it shows: an input or gold file (`git log -1 -- <file>`), the sources of a case or of the dataset (folder links), the measurement files, the code (`src/`, `include/`) for SCIANTIX. Generated files (`input.json`, `output.jsonld`) and `output.txt` (not in git) get no commit link, only their relative path (`schema:contentUrl`) and `nmkos:sha256`. So a regeneration with unchanged sources rewrites every file byte for byte, and a link changes only when what it shows changes. A source with uncommitted changes is reported (export warning, pre-flight MISSING): commit it, then export. The links resolve once those commits are on `github.com/sciantix/sciantix-official`. One fixed commit for every link instead: `ref` in `dataset.toml` (default `HEAD` = per link), `--ref <commit>`, or the environment variable `SCIANTIX_EXPORT_REF`.

## A new dataset

1. Write `validation/<group>/dataset.toml` (copy the Baker one): case prefix, node prefix, sources, labels, criterion, and one `[[observable]]` per measured quantity (catalog variable, output column, scale, unit, measurements file; `measured_scale` and `measured_note` if the published values must be rescaled for the comparison, as for White).
2. Measurements file: two columns, key and value. The key is the case folder name (`key = "case_id"`) or a part of it taken with a regular expression (Baker: `key = '__(\d+)K$'`, the temperature).
3. `python3 -m testing.core.semantic.preflight <group>` until no item is MISSING; DECIDE items are for the supervisors.
4. `python3 -m testing.core.semantic.export <group>`.

## What the export does not do

- It writes no derived node (deviation, judgment, outcome, ranges): the rules of the formalisation generate them.
- It writes no block absent from the input files (e.g. the Cr content, present only in `test_Baker1977__1273K`; when absent SCIANTIX uses 0); the pre-flight reports it.
- It writes no uncertainty of the measured values (not yet in `dataset.toml`).
- The variable catalog, the model catalog and the authoritative sources describe the code, not a dataset: they are in `validation/metadata`, one copy for every dataset.

## IRIs

With `node_prefix = ""` (White) the IRIs are those of mapping v0.6 (`d:case-4000-1`, `d:validation-procedure`, ...). Another dataset needs its own prefix (Baker: `d:baker-1977-case-1273K`, `d:baker-1977-validation-procedure`), so that its procedure and steps do not merge with those of White. With more quantities, `suffix` separates the observations, values and comparisons of the same case (`d:baker-1977-case-1273K-comparison-radius`); all of them observe the same sample and are `val:ExperimentalObservation` / `val:ComputedObservation`, distinguished by `sosa:observedProperty`.
