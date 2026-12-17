"""
sciantix testing suite
author: Giovanni Zullo, Elisa Cappellari
"""

import os
import shutil
import multiprocessing
from testing.core.common import clean_case_dir, run_sciantix, load_named, gold_name_for
from testing.core.compare import compare_outputs


### NEO4MAT - SCIANTIX-DIVA
# Semantic-export failures are collected here rather than turned into test
# failures. A metadata problem must not make a physics test report FAILED, but
# it must not vanish either: runner.py reports the count and exits non-zero.
# Only groups whose folder holds a dataset.toml (White, Baker, ...) export.
SEMANTIC_FAILURES = []
SEMANTIC_CONFIG = "dataset.toml"


def _semantic_modules():
    from testing.core.semantic import dataset, export
    return dataset, export


def _export_case(cli_name, case):
    """Write the JSON/JSON-LD of one case. Returns an error string or None."""
    try:
        dataset, export = _semantic_modules()
        export.export_case(dataset.load(cli_name), case)
        return None
    except Exception as error:
        return f"{type(error).__name__}: {error}"


_CATALOG_WRITTEN = []


def _export_group(cli_name, base_dir):
    """Shared files of the dataset: measurements and validation layer. The
    variable catalog describes the code, not a dataset: it is written once per
    run, in validation/metadata, by the first group that exports (so that a
    run of Baker alone also reads a catalog of the current code)."""
    try:
        dataset, export = _semantic_modules()
        if not _CATALOG_WRITTEN:
            from testing.core.semantic.variable_metadata_export import export_variable_catalog
            export_variable_catalog()
            _CATALOG_WRITTEN.append(True)
        d = dataset.load(cli_name)
        export.export_measurements(d)
        export.export_validation_layer(d)
    except Exception as error:
        print(f"WARNING: semantic catalog export failed for {cli_name} -> {error}")
        SEMANTIC_FAILURES.append((f"{cli_name}/<catalogs>", f"{type(error).__name__}: {error}"))
###


def run_single_case(args):
    """
    Worker function for parallel execution.
    Args:
        args: tuple (cli_name, name, case, mode_gold, extra_outputs, ignore_columns, suite,
                     semantic)
            extra_outputs: e.g. ("thermochemistry_output.txt",) for OC-coupled groups.
            ignore_columns: substrings.
            suite: "verification" or "validation", carried through to the result
                for report display.
            semantic: True if the group has a dataset.toml (NEO4MAT export).
    Returns:
        (test_id, ok, msg, suite, semantic_error) -- ok is True/False/None
        (None = skipped); semantic_error is None or a string. run_group()
        strips semantic_error, so callers keep seeing 4-tuples.
    """
    cli_name, name, case, mode_gold, extra_outputs, ignore_columns, suite, semantic = args
    test_id = f"{cli_name}/{name}"
    output_files = ["output.txt", *extra_outputs]
    semantic_error = None

    try:
        # run phase
        if mode_gold in (0, 1):
            run_sciantix(case)

            ### NEO4MAT - SCIANTIX-DIVA
            # Kept outside the physics check: a metadata problem must never
            # be reported as a failed regression test.
            if semantic:
                semantic_error = _export_case(cli_name, case)
                if semantic_error:
                    print(f"WARNING: semantic export failed for {test_id} -> {semantic_error}")
            ###

            clean_case_dir(case, 0)

        # gold rewrite mode
        if mode_gold in (1, 3):
            for filename in output_files:
                shutil.copy(os.path.join(case, filename),
                            os.path.join(case, gold_name_for(filename)))
            return (test_id, True, None, suite, semantic_error)

        # compare
        mismatched = []
        for filename in output_files:
            out = load_named(case, filename)
            gold = load_named(case, gold_name_for(filename))
            if not compare_outputs(out, gold, abs_tol=1e-8, rel_tol=1e-6,
                                    ignore_columns=ignore_columns):
                mismatched.append(filename)

        if mismatched:
            return (test_id, False, f"Mismatch with gold standard: {', '.join(mismatched)}", suite,
                    semantic_error)

        note = (f"OC unavailable: excluded column(s) matching {list(ignore_columns)}"
                if ignore_columns else None)
        return (test_id, True, note, suite, semantic_error)

    except Exception as e:
        return (test_id, False, str(e), suite, semantic_error)


def discover_cases(base, prefix):
    """
    Find every case directory under `base` (any directory directly containing
    input_settings.txt), at any depth.

    Returns a sorted list of (relative_name, absolute_path).
    """
    found = []
    for dirpath, dirnames, filenames in os.walk(base):
        dirnames.sort()
        if "input_settings.txt" in filenames:
            rel = os.path.relpath(dirpath, base).replace(os.sep, "/")
            if rel == ".":
                rel = os.path.basename(os.path.normpath(base))
            if rel.startswith(prefix):
                found.append((rel, dirpath))
            dirnames[:] = []  # a case directory's subtree is never itself a case

    found.sort(key=lambda item: item[0])
    return found


def run_group(cli_name: str, base_dir: str, prefix: str, mode_gold: int, jobs: int = 1,
              only=None, extra_outputs=(), ignore_columns=(), skip_reason=None,
              skip_is_failure=False, suite=None):
    """
    Generic runner for any test group.

    Args:
        cli_name: folder under verification/ or validation/ (e.g. 'baker')
        base_dir: absolute path to the group's directory
        prefix: test folder prefix (e.g. 'test_Baker')
        mode_gold:
            0 = run + compare
            1 = run + rewrite gold
            2 = compare only
            3 = rewrite gold only
        jobs: number of parallel threads
        only: optional iterable of case names/substrings; when given, only
              matching test folders in the group are run
        extra_outputs: output filenames beyond "output.txt" to gold-compare
        ignore_columns: substrings of column names to exclude from every comparison
        skip_reason: if given, no case is run at all 
        skip_is_failure: when skip_reason is set, report ok=False instead of
              ok=None (used for --oc strict mode and gold-rewrite refusal)
        suite: "verification" or "validation"

    Returns:
        list of (test_name, ok, msg, suite) -- ok is True/False/None
    """

    if not os.path.isdir(base_dir):
        print(f"[ERROR] Test group '{cli_name}' not found: {base_dir}")
        return []

    cases = discover_cases(base_dir, prefix)
    if only:
        cases = [(name, path) for name, path in cases
                 if name in only or any(o in name for o in only)]

    if not cases:
        if only:
            print(f"[WARN] No cases in '{cli_name}' matched {sorted(only)}")
        return []

    if skip_reason:
        status = False if skip_is_failure else None
        return [(f"{cli_name}/{name}", status, skip_reason, suite) for name, _ in cases]

    ### NEO4MAT - SCIANTIX-DIVA
    # Export only when SCIANTIX actually runs (mode-gold 0 or 1).
    semantic = (mode_gold in (0, 1)
                and os.path.isfile(os.path.join(base_dir, SEMANTIC_CONFIG)))
    ###

    tasks = [(cli_name, name, path, mode_gold, extra_outputs, ignore_columns, suite, semantic)
             for name, path in cases]

    print(f"Running {len(tasks)} cases in {cli_name} with {jobs} threads...")

    ### NEO4MAT - SCIANTIX-DIVA
    if semantic:
        _export_group(cli_name, base_dir)
    ###

    results = []

    def collect(res):
        test_id, ok, msg, res_suite, semantic_error = res
        results.append((test_id, ok, msg, res_suite))
        if ok is False:
            print(f"FAILED: {test_id} -> {msg}")
        if semantic_error:
            SEMANTIC_FAILURES.append((test_id, semantic_error))

    if jobs > 1:
        with multiprocessing.Pool(processes=jobs) as pool:
            for res in pool.map(run_single_case, tasks):
                collect(res)
    else:
        for task in tasks:
            collect(run_single_case(task))

    return results
