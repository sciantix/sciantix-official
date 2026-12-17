# Open points

To decide with the supervisors. None of them changes the structure of the graph.

## Mapping

- D1: namespaces `sciantix-variable:`, `white-measurement:`, `baker-measurement:` are provisional (`../mapping/README.md`).
- D2: output rows left out of `output.jsonld`.
- D5: ramp type and "Separate effect" not exported.
- GitHub links in the JSON-LD (solved 17/12/2026): each link points to the last commit that changed what it shows (input or gold file, sources of a case or of the dataset, measurement files, code), no longer to the export commit; generated files get no commit link (`../../testing/core/semantic/README.md`). Still open: a link resolves only once its commit is on `github.com/sciantix/sciantix-official` (not on a fork, not lost in a squash or rebase of the branch).

## Formalisation

- Validation domain: the value of each case is the peak of its input history (value farthest from zero). To confirm.
- Name and definition of the time parameter of the domain (base irradiation or total duration).
- `PhysicalPhenomenon` has no individual.
- The variable of interest and the influential parameters are roles of catalog variables; the ranking of models and parameters (ASN principal phenomena) is not yet in the graph.

## Baker (pre-flight of 4/12/2026)

- Baker (1977) is not among the authoritative sources of ID4.6.2.1 (MISSING).
- DOI `10.1016/0022-3115(77)90195-7` to verify: Pizzocri et al. (2020) give it to two different references, [79] and [120].
- Uncertainty of the measured values not exported (to take from Baker 1977).
- Initial conditions: the Cr content block is present only in `test_Baker1977__1273K`; when absent SCIANTIX uses 0, and the export writes no block (E. Cappellari, 4/12/2026).
- Fission rate, stress and time are the same in the 9 cases: their ranges in the domain have min = max, and the position of CQ3 is undefined for them.

## Vocabularies

- `formalisation/vocab/neo.ttl` and `fukushima.ttl` are kept for terms and definitions; no script loads them (`formalisation/vocab/README.md`).
