import ast
from pathlib import Path

import pytest
import suspects
from suspects import Dependency, api_changes, local_checkout, read_locks
from suspects_capabilities import examples, references, rust_arms


def test_checked_examples_link_to_tests_and_pin_the_source() -> None:
    root = Path(__file__).resolve().parents[1]
    rows = [r for r in examples() if r.startswith("| [")]
    assert rows
    for row in rows:
        _, source, example, revisions, limit, _ = row.split("|")
        path = example.split("](")[1].split(")")[0]
        assert (root / "md" / path).is_file()
        assert source.split("/blob/")[1].split("/")[0] in revisions
        assert limit.strip()


def test_grouped_native_dispatch_excludes_nested_matches() -> None:
    dispatch = """
                5 | 17 => self.process_tap_delay(node, channels, rate)?,
                14 => {
                            3 => {}
                }
                _ => {}
    """
    assert rust_arms(dispatch) == {5, 14, 17}


def test_consumer_distinguishes_constructor_from_parameter() -> None:
    tree = ast.parse(
        "from ufor import musical\n"
        "def export_scale(scale: musical.ScaleScore):\n"
        "    return musical.TuningScore()\n"
        "unrelated.ScaleScore()\n"
    )
    assert sorted(references(tree, ["ScaleScore", "TuningScore"])) == [
        ("ScaleScore", "Export", 2),
        ("TuningScore", "Author", 3),
    ]


def test_python_and_rust_locks_keep_separate_revisions_and_scopes() -> None:
    manifest = """
    [project]
    dependencies = ["ufor>=0.2"]
    [project.optional-dependencies]
    midi = ["middy"]
    """
    uv = """
    [[package]]
    name = "ufor"
    version = "0.3"
    source = { git = "ssh://git@github.com/rec/ufor.git?branch=main#abc" }
    [[package]]
    name = "middy"
    version = "0.3"
    source = { git = "https://github.com/rec/middy#def" }
    [[package]]
    name = "reccy"
    version = "0.2"
    source = { directory = "../reccy" }
    """
    cargo = """
    [[package]]
    name = "ufor"
    source = "git+https://github.com/rec/ufor?rev=ghi#ghi"
    """
    python, midi, local, rust = read_locks("arpeg", manifest, uv, cargo)
    assert (python.scope, python.revision) == ("Python runtime", "abc")
    assert (midi.scope, midi.revision) == ("Python midi", "def")
    assert (local.scope, local.location) == ("Python transitive", "../reccy")
    assert (rust.provider, rust.scope, rust.revision) == ("ufor", "Rust ufor", "ghi")


def test_development_only_project_excludes_itself_and_unrelated_packages() -> None:
    manifest = """
    [project]
    name = "tinkly"
    [dependency-groups]
    dev = ["reccy"]
    """
    uv = """
    [[package]]
    name = "tinkly"
    [[package]]
    name = "pytest"
    [[package]]
    name = "reccy"
    version = "0.2"
    source = { git = "https://github.com/rec/reccy#abc" }
    """
    (edge,) = read_locks("tinkly", manifest, uv, "")
    assert edge.scope == "Python dev"


def test_new_module_new_symbol_removal_and_reexport(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    sources = {
        "locked": {"reccy/old.py": "def removed(): pass"},
        "main": {
            "reccy/checks.py": "class Report: pass",
            "reccy/__init__.py": "from .checks import Report",
        },
        "consumer": {
            "ufor/library.py": (
                "from reccy import checks, Report\n"
                "from reccy.checks import Report\n"
                "from reccy.old import removed\n"
            )
        },
    }
    monkeypatch.setattr(suspects, "sources", lambda repo, revision: sources[revision])
    monkeypatch.setattr(suspects, "compare", lambda *args: "1 behind")
    changes = api_changes(
        tmp_path,
        {"ufor": "consumer", "reccy": "main"},
        Dependency(
            consumer="ufor", provider="reccy", scope="Python runtime", revision="locked"
        ),
    )
    assert len(changes) == 4
    assert "reccy.checks` (absent from locked" in changes[0]
    assert "unresolved re-export" in changes[1]
    assert "reccy.checks.Report` (absent from locked" in changes[2]
    assert "definition removed" in changes[3]


def test_local_source_reports_uncommitted_work(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    assert "unknown" in local_checkout(tmp_path)
    (tmp_path / ".git").mkdir()
    monkeypatch.setattr(
        suspects,
        "git",
        lambda repo, cmd, arg: "123456789" if cmd == "rev-parse" else " M file",
    )
    assert local_checkout(tmp_path) == "local 12345678, dirty"
