"""Check Python files changed by a benchmark contribution."""

import os
import subprocess
import sys
from pathlib import Path

CONFIG = Path(__file__).with_name("pyproject.toml")


def changed_files(base: str) -> list[str]:
    """List tracked Python files changed since the branch point."""
    output = subprocess.check_output(
        [
            "git",
            "diff",
            "--merge-base",
            "--name-only",
            "--no-renames",
            "--diff-filter=AMT",
            "-z",
            base,
            "--",
            "*.py",
            "*.pyi",
        ]
    )
    return [os.fsdecode(name) for name in output.split(b"\0") if name]


def main(base: str) -> int:
    """Check each file in full without importing the benchmark apps."""
    files = changed_files(base)
    if not files:
        print("No changed Python files.")
        return 0

    failed = False
    python = sys.executable
    for args in (["check"], ["format", "--check"]):
        result = subprocess.run(
            [python, "-m", "ruff", *args, "--config", CONFIG, "--", *files],
            check=False,
        )
        failed |= result.returncode != 0

    # Frameworks reuse module names such as server.py and app.views.
    # Check each file independently of other apps and installed packages.
    for path in files:
        result = subprocess.run(
            [python, "-m", "mypy", "--config-file", CONFIG, "--", path],
            check=False,
        )
        failed |= result.returncode != 0
    return int(failed)


if __name__ == "__main__":
    if len(sys.argv) != 2:
        sys.exit("Usage: python .spec/python/check.py <base-ref>")
    sys.exit(main(sys.argv[1]))
