"""Run from showco with its environment and sibling checkouts.

    .venv/bin/python -m pytest -q ../dotfiles/conformance/releases.py

Only read local manifests, locks and Git history. Never invoke deployment.
"""

import tomllib
from pathlib import Path

from packaging.requirements import Requirement
from showco.deployment import releases, update


def test_release_order_respects_declared_runtime_dependencies() -> None:
    root = Path.cwd().parent
    plans = releases.plan_releases(
        releases.SUSPECTS, root, update.run_command_with_timeout
    )
    positions = {p.program.name: i for i, p in enumerate(plans)}
    assert len(positions) == len(plans)
    assert "slyde" not in positions
    assert positions.keys() == set(releases.SUSPECTS)
    for item in plans:
        manifest = item.program.directory / "pyproject.toml"
        project = tomllib.loads(manifest.read_text())["project"]
        consumer = item.program.name
        assert project["name"].lower() == consumer
        for requirement in project.get("dependencies", []):
            provider = Requirement(requirement).name.lower()
            if provider in positions:
                assert positions[provider] < positions[consumer], (provider, consumer)
