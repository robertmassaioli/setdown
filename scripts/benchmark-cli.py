#!/usr/bin/env python3
"""Measure a deterministic end-to-end setdown run on generated inputs."""

from __future__ import annotations

import argparse
from pathlib import Path
import subprocess
import tempfile
import time


def write_lines(path: Path, values: range) -> None:
    with path.open("w", encoding="utf-8", newline="\n") as output:
        for value in values:
            output.write(f"{value:012d}\n")


def main() -> None:
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--lines", type=int, default=100_000,
                        help="number of distinct elements in each generated input (default: 100000)")
    parser.add_argument("--executable", type=Path,
                        help="path to an already-built setdown executable; defaults to 'stack exec -- setdown'")
    parser.add_argument("--keep-fixtures", action="store_true",
                        help="leave the generated input and result files in the temporary directory")
    args = parser.parse_args()
    if args.lines < 2:
        parser.error("--lines must be at least 2")

    temporary = None
    if args.keep_fixtures:
        root = Path(tempfile.mkdtemp(prefix="setdown-cli-benchmark-"))
    else:
        temporary = tempfile.TemporaryDirectory(prefix="setdown-cli-benchmark-")
        root = Path(temporary.name)
    first = root / "first.txt"
    second = root / "second.txt"
    definitions = root / "benchmark.setdown"
    output_dir = root / "results"
    midpoint = args.lines // 2
    write_lines(first, range(args.lines))
    write_lines(second, range(midpoint, midpoint + args.lines))
    definitions.write_text(
        'Overlap: "first.txt" /\\ "second.txt"\n'
        'OnlyFirst: "first.txt" - "second.txt"\n'
        'OnlySecond: "second.txt" - "first.txt"\n'
        'Changed: OnlyFirst >< OnlySecond\n'
        'Combined: (Overlap \\/ OnlyFirst) >< OnlySecond\n',
        encoding="utf-8",
    )

    command = ([str(args.executable)] if args.executable else ["stack", "exec", "--", "setdown"])
    command.extend(["--input", str(definitions), f"--output={output_dir}"])
    start = time.perf_counter()
    subprocess.run(command, cwd=Path.cwd(), check=True, stdout=subprocess.DEVNULL)
    elapsed = time.perf_counter() - start

    outputs = sorted(output_dir.glob("*.txt"))
    total_output_lines = sum(sum(1 for _ in path.open("r", encoding="utf-8")) for path in outputs)
    input_bytes = first.stat().st_size + second.stat().st_size
    print(f"command: {' '.join(command)}")
    print(f"input_files: 2")
    print(f"definitions: 5")
    print(f"elements_per_input: {args.lines}")
    print(f"input_bytes: {input_bytes}")
    print(f"output_files: {len(outputs)}")
    print(f"total_output_lines: {total_output_lines}")
    print(f"elapsed_seconds: {elapsed:.6f}")
    if args.keep_fixtures:
        print(f"fixtures_and_results: {root}")
    elif temporary is not None:
        temporary.cleanup()


if __name__ == "__main__":
    main()
