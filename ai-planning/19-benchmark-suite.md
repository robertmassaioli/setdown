# Proposal: Add a Benchmark Suite

**Date:** 2026-12-11
**Related:** `src/PerformOperations.hs`, `src/ExternalSort.hs`, and the existing test suites

**Status:** Implemented. `setdown.cabal` now defines a Criterion benchmark component. It measures
the pure set operations, file sorting/de-duplication, and in-process evaluation of several
definition graph shapes. `scripts/benchmark-cli.py` measures a generated end-to-end CLI workload.
The benchmark instructions are in the README. Benchmarks are not run as part of pull-request CI.

## Problem

Setdown has unit, property-based, and golden tests, but no benchmark component or performance
harness. Those tests can establish correctness, but they do not show how runtime and memory use
change as input files, set operations, or definition graphs grow. This makes it hard to evaluate
optimizations such as parallel sorting or changes to the merge implementation.

## Goal

Add repeatable benchmarks for the main computational costs in Setdown:

1. Merging already-sorted line sets.
2. Sorting and de-duplicating input files, including chunk splitting and merge behavior.
3. Evaluating a complete `.setdown` file with a range of inputs and definition graphs.

Benchmarks are measurements, not correctness tests. Correctness remains covered by the existing
unit, property-based, and golden tests. Benchmark output should make before/after comparisons
possible and should not make ordinary CI builds flaky.

## Proposed structure

Add a Cabal `benchmark` component, for example `setdown-benchmarks`, with a small deterministic
data generator and benchmark entry point under `bench/`. Criterion is a reasonable harness for
the pure and in-process benchmarks because it supports repeated measurements and grouped size
comparisons. Keep the benchmark-only dependency out of the executable and test components.

For full CLI measurements, provide a script or a separate benchmark group that runs the built
executable against generated fixtures in a fresh temporary directory. Keep fixture generation,
compilation, and cleanup outside the timed interval where possible. Record the benchmark command
and environment alongside results: compiler/Stack resolver, OS, CPU, and dataset parameters.

## Benchmark cases

### 1. Sorted line-set operations

Benchmark `linesSetOperation` directly with sorted, duplicate-free lists. Use several sizes (for
example 1,000; 100,000; and 1,000,000 lines) and vary operand overlap:

- No overlap.
- Partial overlap (around 50%).
- Identical inputs.
- Highly skewed sizes, such as 1,000 versus 1,000,000 lines.

Run each shape for intersection, union, difference, and symmetric difference. This isolates the
linear merge logic in `src/PerformOperations.hs` from filesystem and parser costs. Include a
small correctness check outside the timed section that confirms each generated case's expected
result size and checksum.

### 2. Input sorting and de-duplication

Benchmark `extractAndSortFile` or `splitSortAndMerge` using generated text files. Vary:

- File size and line count, from a small single-chunk input through inputs large enough to create
  multiple chunks.
- Input order: already sorted, reverse sorted, and shuffled.
- Duplicate rate: none, moderate, and high.
- Line length, to exercise byte-based chunk boundaries.

Use a fresh processing directory for each run and clean it after the timed measurement. Report
input bytes and output line count with each case. Include both one input file and several independent
files to measure the parallel sorting path in `extractAndSortFiles`.

### 3. Definition evaluation

Benchmark the in-process evaluation pipeline on generated inputs and definitions. Cover:

- A single binary operation.
- A deeply nested expression that lowers into several transient definitions.
- Many independent retained definitions.
- A shared dependency graph where multiple results reuse the same intermediate definition.
- Duplicate expressions that can be eliminated before evaluation.

Vary total input lines and number of definitions separately so the effects are distinguishable.
Confirm output checksums and counts after each benchmark case.

### 4. End-to-end CLI run

Measure the executable from input parsing through published result files using generated `.setdown`
files. Include a small representative workload and a larger workload with several files and
definitions. Report wall-clock time, input bytes, number of input files, number of definitions,
and total output lines. Keep startup and process-launch costs explicit; do not compare these
numbers directly with in-process Criterion measurements.

## Measurement and reporting

- Keep data generation deterministic, with a fixed seed and documented parameters.
- Capture a baseline before performance changes, and retain machine-readable Criterion output for
  later comparisons.
- Measure peak resident memory for the large sorting cases where a portable method is available;
  otherwise document the platform-specific command used (for example `/usr/bin/time -l` on macOS
  or `/usr/bin/time -v` on Linux).
- Run benchmarks manually or in a dedicated scheduled workflow initially. Keep pull-request CI
  focused on correctness until stable hardware and an acceptable noise threshold are established.
- Do not fail builds on a small percentage slowdown measured on shared, variable hardware. If
  regression thresholds are introduced later, use a controlled runner and compare repeated runs.

## Out of scope

- Replacing or supplementing the existing correctness suites with timed assertions.
- Checking in large generated input files.
- Optimizing a code path before the benchmark demonstrates that it matters.

## Implementation notes

- Criterion's `perRunEnvWithCleanup` gives each file/evaluation measurement a fresh output directory
  and removes it outside the timed action.
- The CLI benchmark is a separate Python script. It can invoke `stack exec -- setdown` or a supplied
  executable path; the default includes Stack startup in the measured wall time.
- Peak resident memory remains a documented, platform-specific manual measurement.
- CI artifact upload and automated regression thresholds remain deferred until results have a
  stable runner and a useful baseline.
