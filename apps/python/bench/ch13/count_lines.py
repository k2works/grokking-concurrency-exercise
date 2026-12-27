#!/usr/bin/env python3
"""Count the code lines of the three versions, as CSV.

Blank lines, comments, Python docstrings, tests and measuring programs are
not counted.
"""

import ast
import re
from pathlib import Path

APPS = Path(__file__).resolve().parents[3]
PYTHON = APPS / "python" / "Chapter 13"
SCALA = APPS / "scala/src/main/scala/concurrency/ch13"
RUST = APPS / "rust/src"

FILES = {
    "matmul": {
        "python": [PYTHON / "matmul/matmul_sequential.py",
                   PYTHON / "matmul/matmul_concurrent.py"],
        "scala": [SCALA / "matmul/MatMul.scala"],
        "rust": [RUST / "ch13/matmul.rs"],
    },
    "wordcount": {
        "python": [PYTHON / "wordcount" / f"{name}.py" for name in
                   ("wordcount_seq", "protocol", "scheduler", "server",
                    "worker")],
        "scala": [SCALA / "mapreduce" / f"{name}.scala" for name in
                  ("WordCountSeq", "Protocol", "Scheduler", "Server",
                   "Worker")],
        "rust": [RUST / "ch13" / f"{name}.rs" for name in
                 ("wordcount_seq", "protocol", "scheduler", "server",
                  "worker")]
        + [RUST / "bin" / f"ch13_{name}.rs" for name in
           ("wordcount_seq", "server", "worker")],
    },
}


def python_lines(text):
    skipped = set()
    for node in ast.walk(ast.parse(text)):
        if isinstance(node, (ast.Module, ast.ClassDef, ast.FunctionDef)) \
                and ast.get_docstring(node) is not None:
            docstring = node.body[0]
            skipped.update(range(docstring.lineno, docstring.end_lineno + 1))
    return [line for number, line in enumerate(text.splitlines(), 1)
            if number not in skipped and not line.lstrip().startswith("#")]


def c_style_lines(text):
    text = text.split("#[cfg(test)]")[0]
    text = re.sub(r"^\s*/\*.*?\*/", "", text, flags=re.S | re.M)
    return [line for line in text.splitlines()
            if not line.lstrip().startswith("//")]


def count(path):
    text = path.read_text(encoding="utf-8")
    lines = python_lines(text) if path.suffix == ".py" \
        else c_style_lines(text)
    return sum(1 for line in lines if line.strip())


if __name__ == "__main__":
    print("problem,language,lines")
    for problem, languages in FILES.items():
        for language, paths in languages.items():
            print(f"{problem},{language},{sum(map(count, paths))}")
