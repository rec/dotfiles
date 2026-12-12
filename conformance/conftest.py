"""Identify the code loaded by each cross-project example."""

import json
import subprocess
import sys
from importlib.metadata import PackageNotFoundError, distribution
from pathlib import Path


def pytest_terminal_summary() -> None:
    for name in PROJECTS:
        if source := getattr(sys.modules.get(name), "__file__", None):
            print(f"{name} {revision(name, Path(source).resolve())}")


def revision(name: str, source: Path) -> str:
    root = source.parent.parent
    if (root / ".git").exists():
        try:
            head = subprocess.check_output(
                ["git", "rev-parse", "HEAD"], cwd=root, text=True
            ).strip()
            changes = subprocess.check_output(
                ["git", "status", "--porcelain", "--", name], cwd=root, text=True
            )
        except (OSError, subprocess.CalledProcessError):
            return "unknown checkout"
        return head + (" (modified package)" if changes else "")
    try:
        package = distribution(name)
    except PackageNotFoundError:
        return "unknown"
    if Path(str(package.locate_file(name))).resolve() != source.parent:
        return "unknown"
    data = json.loads(package.read_text("direct_url.json") or "{}")
    if commit := data.get("vcs_info", {}).get("commit_id"):
        return str(commit)
    return f"{package.version} (revision unknown)"


PROJECTS = (
    "arpeg",
    "baccy",
    "cntrl",
    "dvice",
    "enge",
    "envelfo",
    "lyte",
    "middy",
    "nmr",
    "reccy",
    "recs",
    "safaz",
    "showco",
    "slyde",
    "streamo",
    "tinkly",
    "tuney",
    "ufor",
)
