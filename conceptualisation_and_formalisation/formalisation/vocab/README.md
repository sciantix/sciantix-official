# Vocabularies

| File | Vocabulary | Named graph in the TriG / GraphDB | Loaded by `run_cq_all_cases.py` |
|---|---|---|---|
| `sosa.ttl` | W3C SOSA | `http://www.w3.org/ns/sosa/` | yes |
| `ssn.ttl` | W3C SSN | `http://www.w3.org/ns/ssn/` | yes |
| `ssn-system.ttl` | W3C SSN System | `http://www.w3.org/ns/ssn/systems/` | yes |
| `ssn-ext.ttl` | W3C SSN Extensions (Working Draft) | `http://www.w3.org/ns/ssn/ext` | yes |
| `p-plan.ttl` | P-Plan | `http://purl.org/net/p-plan` | yes |
| `dcat.ttl` | W3C DCAT | `http://www.w3.org/ns/dcat` | yes |
| `csvw.ttl` | W3C CSVW | `http://www.w3.org/ns/csvw` | yes |
| `skos.rdf` | W3C SKOS | `http://www.w3.org/2004/02/skos/core` | yes |
| `neo.ttl` | Nuclear Energy Ontology (NEO) 0.0.1, `https://w3id.org/emmo/domain/neo/neo`, creator E. Ghedini, licence CC BY 4.0; imports EMMO elite 0.0.7 | none | no |
| `fukushima.ttl` | individuals of the Fukushima accident, `https://w3id.org/emmo/domain/neo/fukushima`; imports NEO | none | no |

The named graphs are set in `VOCABS` of `scripts/run_cq_all_cases.py`; `scripts/get_vocab.py` downloads the W3C and P-Plan files when missing.

`neo.ttl` and `fukushima.ttl` are kept as a reference for terms and definitions (for instance NEO classes on nuclear fuel, fission and fission products) for a later alignment. They are not part of the graph. `fukushima.ttl` uses the namespace `https://w3id.org/emmo/emmo-lite#` for its relations, while NEO imports `https://w3id.org/emmo/0.0.7/elite`; its default prefix is still the Protégé one (`untitled-ontology-110`).
