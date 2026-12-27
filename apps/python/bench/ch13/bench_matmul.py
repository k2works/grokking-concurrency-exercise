#!/usr/bin/env python3
"""Measure the matrix multiplication of the Python version.

Prints the median of 5 runs after a warm-up run, as CSV. The Rust and Scala
versions have the same program: ch13_matmul_bench and matMulBench.
"""

import statistics
import sys
import time
from pathlib import Path

sys.path.insert(
    0, str(Path(__file__).resolve().parents[2] / "Chapter 13" / "matmul"))

from matmul_concurrent import matrix_multiply as multiply_par  # noqa: E402
from matmul_sequential import matrix_multiply as multiply  # noqa: E402

SIZES = [32, 64, 128, 256, 512]
RUNS = 5


def matrix(size, seed):
    """Values from 0 to 10. The formula is the same in all languages."""
    return [[(i * 31 + j * 17 + seed) % 11 for j in range(size)]
            for i in range(size)]


def median_seconds(function, a, b):
    def run():
        start = time.perf_counter()
        function(a, b)
        return time.perf_counter() - start

    run()
    return statistics.median(run() for _ in range(RUNS))


if __name__ == "__main__":
    print("language,size,sequential_s,concurrent_s")
    for size in SIZES:
        a, b = matrix(size, 3), matrix(size, 7)
        print(f"python,{size},{median_seconds(multiply, a, b):.6f},"
              f"{median_seconds(multiply_par, a, b):.6f}", flush=True)
