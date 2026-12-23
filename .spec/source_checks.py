"""Select source checks for a pull request or run one language locally."""

import argparse
import json
import os
import subprocess
import sys
from typing import NamedTuple


class SourceCheck(NamedTuple):
    """Match Git pathspecs and pass the changed files to a command."""

    paths: tuple[str, ...]
    command: tuple[str, ...]


CHECKS = {
    "python": SourceCheck(
        ("*.py", "*.pyi"), (sys.executable, ".spec/python/check.py")
    ),
}


def changed_files(base: str, check: SourceCheck) -> list[str]:
    """List added and modified files, treating renames as new paths."""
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
            *check.paths,
        ]
    )
    return [os.fsdecode(name) for name in output.split(b"\0") if name]


def main() -> int:
    """Print the CI language matrix or run a selected check."""
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("base", help="Base branch or commit")
    parser.add_argument("language", nargs="?", choices=CHECKS)
    args = parser.parse_args()
    if args.language is None:
        languages = [
            name
            for name, check in CHECKS.items()
            if changed_files(args.base, check)
        ]
        print(json.dumps(languages))
        return 0

    check = CHECKS[args.language]
    files = changed_files(args.base, check)
    if not files:
        print(f"No changed {args.language} files.")
        return 0
    return subprocess.run([*check.command, *files], check=False).returncode


if __name__ == "__main__":
    sys.exit(main())
