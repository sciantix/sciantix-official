#!/usr/bin/env bash
# Acceptance test of the dataset-export tool (testing/core/semantic).
#
#   bash testing/core/semantic/acceptance_test.sh            (from the repository root)
#
# White (non-regression): with the GitHub links pinned to the commit of the
# committed files (read from them, so the test follows every regeneration),
# the generic export must rewrite the White JSON-LD exactly (git diff empty),
# and CQ1-CQ5 must give the same CSV.
#
# WARNING: step 3 runs git restore on the generated White files and on the
# results: commit (or stash) a regeneration before running this test.
# Baker (new dataset): pre-flight report, export of the 9 cases, rules and
# CQ1-CQ5 on the Baker graph (27 + 27 observations expected).
#
# It runs no SCIANTIX simulation: output.txt of both groups are the committed ones.
# It restores the generated White files and results (JSON, JSON-LD, CSV, TriG),
# never the code of the tool; the Baker JSON-LD stay in the working tree,
# untracked, to be reviewed.

set -u
# commit in the links of the committed White files
REF=$(git show HEAD:validation/white/test_White2004_4000-1/case_metadata.jsonld \
      | grep -o 'blob/[0-9a-f]\{40\}' | head -1 | cut -d/ -f2)
[ -n "$REF" ] || { echo "no pinned commit found in the committed White files"; exit 2; }
FORM=conceptualisation_and_formalisation/formalisation
COMPARE=${COMPARE:-testing/core/semantic/compare_trig_ox.py}
fail=0
step() { printf '\n==================== %s\n' "$*"; }
check() { if [ "$1" -eq 0 ]; then echo "PASS  $2"; else echo "FAIL  $2"; fail=1; fi; }

[ -d testing/core/semantic ] || { echo "run from the repository root"; exit 2; }
echo "branch: $(git branch --show-current)  commit: $(git log --oneline -1)"

step "1. White: generic export with links pinned to ${REF:0:8}"
SCIANTIX_EXPORT_REF=$REF python3 -m testing.core.semantic.export white
check $? "export of White runs"
# only the generated files of White (the code metadata in validation/metadata
# is not written by this export)
GEN=('validation/white/*.json' 'validation/white/*.jsonld')
git diff --stat -- "${GEN[@]}"
git diff --quiet -- "${GEN[@]}"
check $? "White JSON-LD and JSON identical to the committed files (git diff empty)"
git status --short -- "${GEN[@]}" | grep '^??' && { echo "FAIL  new untracked JSON files under validation/white"; fail=1; }

step "2. White: rules and CQ1-CQ5"
cp $FORM/results/NEO4MAT_SCIANTIX_validation_graph_v0.6.trig /tmp/trig_before.trig
(cd $FORM && python3 scripts/run_cq_all_cases.py --group white > /tmp/cq_white.txt 2>&1)
check $? "run_cq_all_cases.py --group white"
grep -E 'triples loaded|triples generated|cq5_outcome' /tmp/cq_white.txt
git diff --quiet -- "$FORM/results/*.csv"
check $? "CSV of CQ1-CQ5 identical"
if [ -f "$COMPARE" ]; then
  python3 "$COMPARE" /tmp/trig_before.trig $FORM/results/NEO4MAT_SCIANTIX_validation_graph_v0.6.trig | tail -3
  python3 "$COMPARE" /tmp/trig_before.trig $FORM/results/NEO4MAT_SCIANTIX_validation_graph_v0.6.trig | grep -q 'RESULT: same dataset'
  check $? "TriG: same dataset (blank nodes canonicalised)"
else
  echo "SKIP  TriG comparison: $COMPARE not found"
fi

step "3. White: restore the committed files"
git restore -- "${GEN[@]}" "$FORM/results/*.csv" "$FORM/results/*.trig"
git restore -- "$FORM/data" 2>/dev/null || true
git status --short -- validation/white $FORM

step "4. Baker: pre-flight"
python3 -m testing.core.semantic.preflight baker
echo "(exit code $?: 1 = at least one MISSING item; the export can still run)"

step "5. Baker: export"
python3 -m testing.core.semantic.export baker
check $? "export of Baker runs"
n=$(ls validation/baker/test_Baker1977__*/case_metadata.jsonld 2>/dev/null | wc -l)
[ "$n" -eq 9 ]; check $? "9 case_metadata.jsonld written ($n)"

step "6. Baker: rules and CQ1-CQ5"
(cd $FORM && python3 scripts/run_cq_all_cases.py --group baker > /tmp/cq_baker.txt 2>&1)
check $? "run_cq_all_cases.py --group baker"
grep -E 'triples loaded|triples generated|^== ' /tmp/cq_baker.txt
nm=$(grep -c 'val:ExperimentalObservation' validation/baker/metadata/experimental/baker_experimental_measurements.jsonld)
nc=$(cat validation/baker/test_Baker1977__*/case_metadata.jsonld | grep -c '"val:ComputedObservation"')
echo "observations: $nm measured + $nc computed"
[ "$nm" -eq 27 ] && [ "$nc" -eq 27 ]; check $? "27 + 27 observations"
echo "full output: /tmp/cq_baker.txt; results in $FORM/results/baker/"

step "result"
[ $fail -eq 0 ] && echo "ACCEPTANCE TEST PASSED" || echo "ACCEPTANCE TEST: CHECK THE FAIL LINES ABOVE"
exit $fail
