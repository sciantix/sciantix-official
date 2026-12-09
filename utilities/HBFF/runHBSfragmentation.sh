#!/bin/bash
# author: E.Cappellari, POLIMI-CEA 2026
set -e  # stop on error

# =============================================================================
# The whole HBS-fragmentation loop (iHighBurnupStructureFragmentation) in one command (the formation:
# utilities/HBSformation/runHBSformation.sh).
#
#   1. build SCIANTIX
#   2. run the regression cases of the fragmentation against their gold files: the suites hbs_nfir, hbs_bianco2015,
#      hbs_hiernaut2008 and hbs_turnbull2015, every test with the five models, test_[<test>_]<model>:
#      jernkvist, kulacsy, lefm (options 1, 2, 3), j19damage (option 4, mean field of J19) and mmm (option 4 with the
#      s_hat of MMM, input_hbs_shat.txt)
#   3. pore_distribution.py: the figures of option 4 (pore EoS, classes, rupture, release; used by the paper draft)
#      into utilities/HBFF/figures, and its STATES against the output.txt of regression/hbs_nfir/test_j19damage
#   4. the figures of every suite against its data, regression/<suite>/plot.py (figures/<model>/ of the suite)
#   5. the long steps, only when asked:
#        --long              pore_distribution.py --mmm-inputs (rewrites utilities/HBFF/mmm_inputs/, the runs of MMM),
#                            calibrate_sigma_r.py (sigma_R of the stress criterion on the NFIR anneal, ~11 min) and
#                            vent_frag_tests.py (option 4 with MMM in out-of-pile transients, ~30 s a SCIANTIX run, into
#                            ~/mmm/results/vent_frag/sciantix_tests)
#        --mmm-tree <tree>   mmm_surrogate.py --fit <tree>: the surrogate of s_hat over the MMM runs at or below <tree>
#                            (mmm_outputs/surrogate_<load>_sciantix.txt, ~3.5 min); before calibrate_sigma_r.py, which
#                            reads it
# A failing step does not stop the next ones: the status is carried to the end.
#
# Usage
#   ./utilities/HBFF/runHBSfragmentation.sh                  # steps 1-4
#   ./utilities/HBFF/runHBSfragmentation.sh --no-build       # reuse the existing build/sciantix.x
#   ./utilities/HBFF/runHBSfragmentation.sh --no-run         # no SCIANTIX run: the existing output.txt against the golds
#   ./utilities/HBFF/runHBSfragmentation.sh --no-figures     # without step 4
#   ./utilities/HBFF/runHBSfragmentation.sh --gold           # re-bless the gold files (only after checking that the
#                                                            # change is meant; with --no-run from the existing output.txt)
#   ./utilities/HBFF/runHBSfragmentation.sh --long           # also the long steps
#
# Cases named <suite>.<case> run alone, in place of the four suites (the figures still cover every suite, from the
# output.txt they find), e.g. the quick loop on the NFIR cases of option 4:
#   ./utilities/HBFF/runHBSfragmentation.sh --no-build --hbs_nfir.j19damage --hbs_nfir.mmm
# =============================================================================

# Move to the project root, whatever directory this was called from.
cd "$(dirname "$0")/../.."
ROOT="$PWD"
SUITES=(hbs_nfir hbs_bianco2015 hbs_hiernaut2008 hbs_turnbull2015)

BUILD=1
RUN=1
FIGURES=1
GOLD=0
LONG=0
MMM_TREE=""
CASES=()

while [ $# -gt 0 ]; do
    case "$1" in
        --no-build)   BUILD=0 ;;
        --no-run)     RUN=0 ;;
        --no-figures) FIGURES=0 ;;
        --gold)       GOLD=1 ;;
        --long)       LONG=1 ;;
        --mmm-tree)   shift; MMM_TREE="${1:?--mmm-tree needs the tree of the MMM runs}" ;;
        --*.*)        CASES+=("$1") ;;
        *)            echo "unknown argument '$1': see the usage at the top of $0" >&2; exit 2 ;;
    esac
    shift
done

JOBS=$(nproc 2>/dev/null || echo 4)
if [ "$RUN" -eq 1 ]; then
    MODE_GOLD=$GOLD           # 0 run + compare, 1 run + gold
else
    MODE_GOLD=$((2 + GOLD))   # 2 compare, 3 gold from the existing output.txt
fi

if [ "$BUILD" -eq 1 ]; then
    echo "===== COMPILING SCIANTIX ====="
    ./Allmake.sh
else
    echo "===== BUILD SKIPPED (--no-build) ====="
fi
if [ ! -x "$ROOT/build/sciantix.x" ]; then
    echo "$ROOT/build/sciantix.x is not there -- drop --no-build" >&2
    exit 1
fi

echo ""
if [ ${#CASES[@]} -gt 0 ]; then
    SELECTION=("${CASES[@]}")
else
    SELECTION=("${SUITES[@]/#/--}")
fi
echo "===== HBS FRAGMENTATION CASES AND THEIR GOLD (${SELECTION[*]}; --mode-gold $MODE_GOLD, $JOBS threads) ====="
REGRESSION_STATUS=0
python3 -m regression.runner "${SELECTION[@]}" -j "$JOBS" --mode-gold "$MODE_GOLD" || REGRESSION_STATUS=$?

echo ""
echo "===== PYTHON OF OPTION 4: FIGURES, STATES OF pore_distribution.py AGAINST output.txt ====="
CHECK_STATUS=0
if [ "$LONG" -eq 1 ]; then
    python3 utilities/HBFF/pore_distribution.py --mmm-inputs || CHECK_STATUS=$?
else
    python3 utilities/HBFF/pore_distribution.py || CHECK_STATUS=$?
fi

PLOT_STATUS=0
if [ "$FIGURES" -eq 1 ]; then
    for suite in "${SUITES[@]}"; do
        echo ""
        echo "===== FIGURES OF regression/$suite AGAINST ITS DATA ====="
        python3 "regression/$suite/plot.py" || PLOT_STATUS=$?
    done
else
    echo ""
    echo "===== FIGURES OF THE SUITES SKIPPED (--no-figures) ====="
fi

LONG_STATUS=0
if [ -n "$MMM_TREE" ]; then
    echo ""
    echo "===== SURROGATE OF s_hat OVER THE MMM RUNS ($MMM_TREE) ====="
    python3 utilities/HBFF/mmm_surrogate.py --fit "$MMM_TREE" || LONG_STATUS=$?
fi
if [ "$LONG" -eq 1 ]; then
    echo ""
    echo "===== CALIBRATION OF sigma_R ON THE NFIR ANNEAL ====="
    python3 utilities/HBFF/calibrate_sigma_r.py || LONG_STATUS=$?
    echo ""
    echo "===== VENTING AND FRAGMENTATION TESTS OF OPTION 4 ====="
    python3 utilities/HBFF/vent_frag_tests.py || LONG_STATUS=$?
fi

FIGURE_DIRS="$ROOT/utilities/HBFF/figures and $ROOT/regression/{$(IFS=,; echo "${SUITES[*]}")}/figures"
echo ""
if [ "$REGRESSION_STATUS" -ne 0 ] || [ "$CHECK_STATUS" -ne 0 ] || [ "$PLOT_STATUS" -ne 0 ] || [ "$LONG_STATUS" -ne 0 ]; then
    echo "===== DONE, WITH FAILURES ====="
    if [ "$REGRESSION_STATUS" -ne 0 ]; then
        echo "a case disagrees with its gold (or has none): see the table above and regression/report.html;"
        echo "    re-bless with --gold only after checking that the change is meant"
    fi
    if [ "$CHECK_STATUS" -ne 0 ]; then
        echo "pore_distribution.py: STATES is stale against output.txt, see its lines above"
    fi
    if [ "$PLOT_STATUS" -ne 0 ]; then
        echo "a plot.py of the suites failed, see its traceback above"
    fi
    if [ "$LONG_STATUS" -ne 0 ]; then
        echo "a long step (mmm_surrogate.py, calibrate_sigma_r.py, vent_frag_tests.py) failed, see above"
    fi
    echo "figures in $FIGURE_DIRS"
    exit 1
fi
echo "===== DONE ====="
echo "figures in $FIGURE_DIRS"
