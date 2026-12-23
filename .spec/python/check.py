"""Check Python files changed by a benchmark contribution."""

import subprocess
import sys
from pathlib import Path

CONFIG = Path(__file__).with_name("pyproject.toml")


def main(files: list[str]) -> int:
    """Check each file in full without importing the benchmark apps."""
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
    if not sys.argv[1:]:
        sys.exit("Usage: python .spec/python/check.py <file> ...")
    sys.exit(main(sys.argv[1:]))
