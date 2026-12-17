# NEO4MAT layer of SCIANTIX: validation knowledge graph

Branch `neo4mat/v1-Dario-organized` of the fork `DarioMancini/sciantix-official`, built on `project/NEO4MAT_DIVA` @ `796a4095`. MSc thesis of D. Mancini (Politecnico di Milano), NEO4MAT objective O3, CONNECT-NM.

The layer turns the SCIANTIX separate-effect validation on White (2004) and Baker (1977) into an RDF graph. The graph answers five competency questions (CQ1–CQ5) with SPARQL queries; the deviation of CQ1 is the one of `validation/white/parity_plot.py`.

This file is the entry point: what is where, how to run it, and which SCIANTIX files were changed (the list needed to port the layer to another SCIANTIX version).

## The three steps

| Step | What it is | Where |
|---|---|---|
| 1. Conceptualisation | the conceptual validation graph (8 stages, 4 sub-schemes, 5 CQ), presented on 6/11/2026 | `conceptualisation/` |
| 2. Mapping | the regression runner writes, for each case, JSON-LD files whose every key is an IRI: they are the individuals (ABox) of the graph | code in `testing/core/` and `validation/`, description in `mapping/` |
| 3. Formalisation | TBox (33 classes with sourced definitions), two CONSTRUCT rules, five CQ queries, views, results | `formalisation/` |

`docs/` holds what changed from the conceptual graph and the open points.

## Folder map

```
conceptualisation_and_formalisation/
  README.md                this file
  conceptualisation/       conceptual graph (PDF)
  mapping/                 how the txt files become JSON-LD; decisions D1-D6; checks
  formalisation/           ontology/ (TBox), rules/, queries/, views/, scripts/, vocab/,
                           data/derived/ and results/ (White; baker/ subfolders for Baker)
  docs/                    changes from the conceptual graph; open points

testing/
  core/generic_runner.py   calls the export for every group with a dataset.toml
  core/semantic/           dataset-export tool (generic export, variable catalog from the
                           C++ source, pre-flight, acceptance test)

validation/
  metadata/                code metadata, read by every dataset: variable and model
                           catalogs, authoritative sources (ID4.6.2.1), JSON schemas
  white/dataset.toml       White configuration
  white/metadata/          White JSON-LD: measurements, validation layer
  white/test_White2004_*/  per case: input.json, output.json, output.jsonld, case_metadata.jsonld
  baker/dataset.toml, baker/metadata/, baker/test_Baker1977__*/   same for Baker
```

## How to run

Requirements: Python 3.10 or later (`tomllib` on 3.11+, otherwise the TOML reader of `testing/core/semantic`), `python3 -m pip install rdflib pyoxigraph`; Graphviz for the figures. The CI of the repository (`.github/workflows/ci.yml`) runs `python3 -m testing.runner --mode-gold 0` (every group) with Python 3.10: the export of White and Baker runs there too; it needs only the standard library.

```bash
# from the repository root
./Allmake.sh
python3 -m testing.runner -j $(nproc) --white    # 43 cases: run, compare with gold, JSON-LD export
python3 -m testing.runner --baker                # 9 cases, same
python3 -m testing.core.semantic.export white    # JSON-LD only, from the committed output.txt (no run)
bash testing/core/semantic/acceptance_test.sh    # White unchanged, Baker exported and queried

cd conceptualisation_and_formalisation/formalisation
python3 scripts/run_cq_all_cases.py                 # every dataset: White -> results/, Baker -> results/baker/
python3 scripts/run_cq_all_cases.py --group baker   # one dataset only
python3 scripts/draw_view.py                        # figures -> results/figures/
```

GraphDB: one file per dataset, `formalisation/results/NEO4MAT_SCIANTIX_validation_graph_v0.6.trig` (White) or `formalisation/results/baker/NEO4MAT_SCIANTIX_validation_graph_baker.trig`. Repository with ruleset RDFS (Optimized); the vocabularies are already in named graphs.

Expected results (SCIANTIX 2.5, 17/12/2026): White 43/43 PASS; 47 446 triples (TBox + 91 JSON-LD files); 817 + 32 triples from the rules; 86 observations; CQ5 33 satisfactory, 10 unsatisfactory (measured swelling times 2, as in `parity_plot.py`). Baker: 15 237 triples (TBox + 23 JSON-LD files); 513 + 32 triples from the rules; 27 + 27 observations; CQ5 27 satisfactory.

## SCIANTIX files changed (for porting)

Compared with `796a4095` (`project/NEO4MAT_DIVA`). Nothing under `src/` or `include/` was changed.

| File | Change |
|---|---|
| `testing/core/generic_runner.py` | export for every group with `validation/<group>/dataset.toml` (before: White only); the export stays outside the physics try/except |
| `testing/core/semantic/variable_metadata_export.py` (was `validation/white/`; the White wrapper `semantic_export.py` was removed) | `sciantix-variable:` prefix declared in the `@context`; QUDT namespace `http`; labels with `@en`; unit text as `schema:unitText`; values per material or gas as `schema:PropertyValue` |

New files: `testing/core/semantic/` (tool), `validation/metadata/` (code metadata, was `validation/white/metadata/`), `validation/white/dataset.toml`, `validation/baker/dataset.toml`, `validation/white/metadata/validation/white_validation.jsonld`, `validation/baker/metadata/`, the whole `conceptualisation_and_formalisation/`.

Generated files (rewritten by the runner, not to port by hand): `metadata/experimental/*.jsonld`, `metadata/validation/*_validation.jsonld`, `metadata/variables/sciantix_variable_catalog.jsonld`, and the four JSON / JSON-LD files of each case. On a new SCIANTIX version: run the regression, then `run_cq_all_cases.py`.

GitHub links inside the JSON-LD (`prov:atLocation`): every link points to the commit that last changed what it shows: an input or gold file (`git log -1 -- <file>`), the sources of a case or of the dataset (folder links), the measurement files, the code (`src/`, `include/`) for SCIANTIX. Generated files (`input.json`, `output.jsonld`) and `output.txt` (not in git) get no commit link, only their relative path (`schema:contentUrl`) and `nmkos:sha256`. So a regeneration with unchanged sources rewrites every file byte for byte, and a link changes only when what it shows changes. A source with uncommitted changes is reported (export warning, pre-flight MISSING): commit it, then export. The links resolve once those commits are on `github.com/sciantix/sciantix-official`. Details: `testing/core/semantic/README.md`.

## History of the branch

| Commit | Content |
|---|---|
| `838cb59e` | mapping v0.6: JSON-LD of the 43 White cases importable as ABox |
| `7acec94` … `eea39a7` | 12 commits of E. Cappellari: `formalisation/` in the repository, `run_cq_all_cases.py` (Oxigraph), results on 43 cases, views, TriG |
| `bde8dde6` | dataset-export tool: generic export, Baker dataset |
| last commit | organisation: this README, `mapping/`, `docs/`, conceptual graph, single TBox, `neo.ttl` and `fukushima.ttl` in `vocab/` |
