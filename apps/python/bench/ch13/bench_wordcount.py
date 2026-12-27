#!/usr/bin/env python3
"""Measure the word count of all three languages as separate processes.

Usage: bench_wordcount.py <Rust binary directory> <Scala classpath>

The times include the start of the processes: from the start of the program
(sequential) or of the workers (distributed) until the result is written.
Prints the median of 5 runs, as CSV. "copies" is how often the 45 sample
files are repeated.
"""

import shutil
import statistics
import subprocess
import sys
import tempfile
import time
from pathlib import Path

SOURCE = Path(__file__).resolve().parents[2] / "Chapter 13" / "wordcount"
COPIES = [1, 20]
WORKERS = [1, 2, 4]
RUNS = 5
SERVING = "Serving"


def commands(rust, classpath, code, data):
    """The sequential, server and worker commands of each language."""
    java = ["java", "-cp", classpath]
    package = "concurrency.ch13.mapreduce."
    return {
        "python": ([sys.executable, code / "wordcount_seq.py"],
                   [sys.executable, "-u", code / "server.py"],
                   [sys.executable, code / "worker.py"]),
        "scala": ([*java, package + "wordCountSeq", data],
                  [*java, package + "wordCountServer", data],
                  [*java, package + "wordCountWorker"]),
        "rust": ([rust / "ch13_wordcount_seq", data],
                 [rust / "ch13_server", data],
                 [rust / "ch13_worker"]),
    }


def prepare(directory, copies):
    """Copy the Python code, and the sample files `copies` times."""
    code = directory / "code"
    data = code / "input_files"
    data.mkdir(parents=True)
    (code / "temp").mkdir()
    for file in SOURCE.glob("*.py"):
        shutil.copy(file, code)
    for file in (SOURCE / "input_files").glob("*.txt"):
        for i in range(copies):
            shutil.copy(file, data / f"{i:02}-{file.name}")
    return code, data


def time_sequential(command, cwd):
    start = time.perf_counter()
    subprocess.run(command, cwd=cwd, check=True, stdout=subprocess.DEVNULL,
                   stderr=subprocess.DEVNULL)
    return time.perf_counter() - start


def time_distributed(server_command, worker_command, count, cwd):
    server = subprocess.Popen(server_command, cwd=cwd, text=True,
                              stdout=subprocess.PIPE,
                              stderr=subprocess.DEVNULL)
    while not server.stdout.readline().startswith(SERVING):
        pass
    start = time.perf_counter()
    workers = [subprocess.Popen(worker_command, cwd=cwd,
                                stdout=subprocess.DEVNULL,
                                stderr=subprocess.DEVNULL)
               for _ in range(count)]
    server.stdout.read()
    server.wait()
    seconds = time.perf_counter() - start
    for worker in workers:
        worker.wait()
    return seconds


def main():
    rust, classpath = Path(sys.argv[1]).resolve(), sys.argv[2]
    print("language,copies,workers,seconds")
    for copies in COPIES:
        with tempfile.TemporaryDirectory() as directory:
            code, data = prepare(Path(directory), copies)
            for language, (sequential, server, worker) in commands(
                    rust, classpath, code, data).items():
                runs = [time_sequential(sequential, code)
                        for _ in range(RUNS)]
                print(f"{language},{copies},0,"
                      f"{statistics.median(runs):.3f}", flush=True)
                for count in WORKERS:
                    runs = [time_distributed(server, worker, count, code)
                            for _ in range(RUNS)]
                    print(f"{language},{copies},{count},"
                          f"{statistics.median(runs):.3f}", flush=True)


if __name__ == "__main__":
    main()
