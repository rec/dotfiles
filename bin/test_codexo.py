import importlib.util
import json
import sqlite3
import subprocess
import sys
from contextlib import closing, nullcontext
from importlib.machinery import SourceFileLoader
from io import StringIO
from pathlib import Path

import pytest
import tomllib
from pytest_regressions.file_regression import FileRegressionFixture

spec = importlib.util.spec_from_file_location(
    "codexo",
    Path(__file__).with_name("codexo"),
    loader=SourceFileLoader("codexo", str(Path(__file__).with_name("codexo"))),
)
assert spec is not None and spec.loader is not None
codexo = importlib.util.module_from_spec(spec)
sys.modules[spec.name] = codexo
spec.loader.exec_module(codexo)


def test_icons_list_reports_five_sources_for_projects_with_pinned_chats(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, capsys: pytest.CaptureFixture[str]
) -> None:
    server = codexo.AppServer(StringIO(), StringIO())
    worktree = tmp_path / "linked worktree"
    sibling = tmp_path / "sibling worktree"
    worktree.mkdir()
    sibling.mkdir()
    (tmp_path / "README.md").write_text("# 🧿 `alpha`: A safer writer 🧿\n")
    (tmp_path / "pyproject.toml").write_text(
        '[project]\ndescription = "🧿 A safer writer for files and streams 🧿"\n'
    )

    def request(method: str, params: dict[str, object]) -> dict[str, object]:
        if method == "thread/list":
            assert params["sectionId"] == codexo.PINNED_SECTION_ID
            assert params["sortKey"] == "section_position"
            return {
                "data": [
                    {
                        "id": p,
                        "name": f"🧷 {p} 🧷",
                        "cwd": str(worktree if p == "linked" else tmp_path),
                        "updatedAt": 0,
                        "status": {},
                        "projectId": "zeta" if p == "zeta" else None,
                    }
                    for p in ["zeta", "alpha", "linked"]
                ]
            }
        assert method == "project/list"
        return {
            "data": [
                {"id": "zeta", "name": "🐶 zeta 🐶", "roots": []},
                {
                    "id": "unused",
                    "name": "unused",
                    "roots": [{"path": str(sibling)}],
                },
                {
                    "id": "alpha",
                    "name": "🧿 alpha 🧿",
                    "roots": [{"path": str(tmp_path)}],
                },
            ]
        }

    def run(
        args: list[str], *, cwd: Path, **kwargs: object
    ) -> subprocess.CompletedProcess[str]:
        assert args == ["git", "worktree", "list", "--porcelain", "-z"]
        assert cwd == worktree.resolve()
        return subprocess.CompletedProcess(
            args,
            0,
            f"worktree {tmp_path}\0\0worktree {worktree}\0\0worktree {sibling}\0\0",
        )

    monkeypatch.setattr(codexo.subprocess, "run", run)
    monkeypatch.setattr(server, "request", request)
    monkeypatch.setattr(codexo, "app_server", lambda *a, **k: nullcontext(server))
    monkeypatch.setattr(codexo, "github_description", lambda p: "🧷 A safer writer 🧷")
    monkeypatch.setattr(sys, "argv", ["codexo", "icons", "list"])

    codexo.main()

    alpha, zeta = tomllib.loads(capsys.readouterr().out)["projects"]
    assert alpha["codex_project"] == "🧿 alpha 🧿"
    assert alpha["pyproject"] == "🧿 A safer writer for files and streams 🧿"
    assert alpha["github"] == "🧷 A safer writer 🧷"
    assert alpha["README"] == "🧿 `alpha`: A safer writer 🧿"
    assert alpha["codex_chats"] == ["🧷 alpha 🧷", "🧷 linked 🧷"]
    assert zeta["codex_project"] == "🐶 zeta 🐶"


@pytest.mark.parametrize("dry_run", [None, "-d", "--dry-run"])
def test_icons_fix_applies_choices_and_preserves_chat_suffixes(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    dry_run: str | None,
) -> None:
    monkeypatch.setenv("CODEX_HOME", str(tmp_path))
    readme = tmp_path / "README.md"
    readme.write_bytes("# 🧿 `middy`: A safer writer 🧿\r\n\r\nBody.\r\n".encode())
    pyproject = tmp_path / "pyproject.toml"
    pyproject.write_text('[project]\ndescription = "🧿 A longer description 🧿"\n')
    server = codexo.AppServer(StringIO(), StringIO())
    mutations: list[tuple[str, dict[str, object]]] = []

    def request(method: str, params: dict[str, object]) -> dict[str, object]:
        if method == "thread/list":
            assert params["sectionId"] == codexo.PINNED_SECTION_ID
            assert params["sortKey"] == "section_position"
            return {
                "data": [
                    {
                        "id": "chat",
                        "name": "middy (slight return)",
                        "cwd": str(tmp_path),
                        "updatedAt": 0,
                        "status": {},
                        "projectId": "project",
                    }
                ]
            }
        if method == "project/list":
            return {
                "data": [
                    {
                        "id": "project",
                        "name": "middy",
                        "roots": [{"path": str(tmp_path)}],
                    }
                ]
            }
        mutations.append((method, params))
        return {}

    commands: list[list[str]] = []

    def run(args: list[str], **kwargs: object) -> subprocess.CompletedProcess[str]:
        commands.append(args)
        stdout = str(tmp_path) + "\n" if args[1] == "rev-parse" else ""
        return subprocess.CompletedProcess(args, 0, stdout)

    answers = iter(["2", "🐶"])
    monkeypatch.setattr("builtins.input", lambda p: next(answers))
    monkeypatch.setattr(server, "request", request)
    monkeypatch.setattr(codexo, "app_server", lambda *a, **k: nullcontext(server))
    monkeypatch.setattr(
        codexo,
        "desktop_server",
        lambda: pytest.fail("Icons must work without the bridge"),
    )
    monkeypatch.setattr(codexo, "github_description", lambda p: "🧷 A safer writer 🧷")
    monkeypatch.setattr(codexo.subprocess, "run", run)
    monkeypatch.setattr(
        sys, "argv", ["codexo", "icons", "fix", *([dry_run] if dry_run else [])]
    )

    codexo.main()

    output = capsys.readouterr().out
    assert "1. A longer description" in output
    assert output.count("2. A safer writer") == 1
    assert "🐶 middy 🐶 (slight return)" in output
    if dry_run:
        assert not commands and not mutations
        assert (
            tomllib.loads(pyproject.read_text())["project"]["description"]
            == "🧿 A longer description 🧿"
        )
        assert readme.read_bytes().startswith("# 🧿".encode())
    else:
        assert (
            tomllib.loads(pyproject.read_text())["project"]["description"]
            == "🐶 A safer writer 🐶"
        )
        assert (
            readme.read_bytes()
            == "# 🐶 `middy`: A safer writer 🐶\r\n\r\nBody.\r\n".encode()
        )
        assert commands[-2][-2:] == ["pyproject.toml", "README.md"]
        assert commands[-2][:3] == ["git", "commit", "--only"]
        assert commands[-1] == [
            "gh",
            "repo",
            "edit",
            "--description",
            "🐶 A safer writer 🐶",
        ]
        assert mutations[0] == (
            "project/update",
            {"projectId": "project", "name": "🐶 middy 🐶"},
        )
        assert mutations[1] == (
            "thread/name/set",
            {"threadId": "chat", "name": "🐶 middy 🐶 (slight return)"},
        )
        assert len(mutations) == 2


@pytest.mark.parametrize(
    ("pyproject", "github", "prompts", "answers", "icon"),
    [
        ("🧿 A writer 🧿", "🧿 A writer 🧿", [], [], ""),
        ("🧿 A writer 🧿", "🧿 A safer writer 🧿", ["Description"], ["1"], "🧿"),
        ("🧿 A writer 🧿", "🧷 A writer 🧷", ["Icon"], ["1"], "🧿"),
        ("A writer", "A writer", ["Icon"], ["🐶"], "🐶"),
        ("A writer", "A safer writer", ["Description", "Icon"], ["1", "🐶"], "🐶"),
    ],
)
def test_icons_fix_prompts_for_conflicts_and_accepts_new_icons(
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    tmp_path: Path,
    pyproject: str,
    github: str,
    prompts: list[str],
    answers: list[str],
    icon: str,
) -> None:
    monkeypatch.setenv("CODEX_HOME", str(tmp_path))
    info = codexo.ProjectIcons(
        project=codexo.AppProject(id="project", name="writer", roots=[]),
        chats=[],
        directory=None,
        pyproject=pyproject,
        readme=None,
        github=github,
    )
    server = codexo.AppServer(StringIO(), StringIO())
    monkeypatch.setattr(codexo, "pinned_project_icons", lambda s: iter([info]))
    monkeypatch.setattr(codexo, "app_server", lambda *a, **k: nullcontext(server))
    monkeypatch.setattr(sys, "argv", ["codexo", "icons", "fix", "-d"])
    replies = iter(answers)
    monkeypatch.setattr("builtins.input", lambda p: next(replies))

    codexo.main()

    output = capsys.readouterr().out
    assert [p for p in ("Description", "Icon") if f"{p}:\n\n" in output] == prompts
    if icon:
        assert f"Codex project: writer -> {icon} writer {icon}" in output
    else:
        assert output == ""


def test_icons_fix_repairs_pinned_title_suffixes_without_prompting_again(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch
) -> None:
    server = codexo.AppServer(StringIO(), StringIO())
    info = codexo.ProjectIcons(
        project=codexo.AppProject(id="project", name="🤖 cntrl 🤖", roots=[]),
        chats=[
            codexo.Chat(id=str(i), name=t, cwd=tmp_path, updatedAt=0, status={})
            for i, t in enumerate(
                [
                    "cntrl - main",
                    "🤖 cntrl - browser 🤖",
                    "cntrl (units)",
                    "cntrl-other",
                ]
            )
        ],
        directory=tmp_path,
        pyproject="🤖 A controller 🤖",
        readme=None,
        github=None,
    )
    renames: dict[str, str] = {}

    def request(method: str, params: dict[str, str]) -> dict[str, object]:
        assert method == "thread/name/set"
        renames[params["threadId"]] = params["name"]
        return {}

    monkeypatch.setattr(codexo, "pinned_project_icons", lambda s: iter([info]))
    monkeypatch.setattr(server, "request", request)
    monkeypatch.setattr("builtins.input", lambda p: pytest.fail("Unexpected prompt"))
    monkeypatch.setattr(
        codexo,
        "update_icon_files",
        lambda *a: pytest.fail("Unexpected repository edit"),
    )

    codexo.fix_icons(server, tmp_path / "absent.sqlite", dry_run=False)

    assert renames["0"] == "🤖 cntrl 🤖 - main"
    assert renames["1"] == "🤖 cntrl 🤖 - browser"
    assert renames["2"] == "🤖 cntrl 🤖 (units)"
    assert len(renames) == 3


@pytest.mark.parametrize(
    ("dry_run", "desktop_open"), [(True, True), (False, True), (False, False)]
)
def test_icons_fix_synchronizes_saved_desktop_labels_with_a_backup(
    tmp_path: Path, monkeypatch: pytest.MonkeyPatch, dry_run: bool, desktop_open: bool
) -> None:
    home = tmp_path.resolve()
    database = home / ".codex-global-state.sqlite"
    projects = {
        "desktop-writer": {
            "id": "desktop-writer",
            "name": "writer",
            "rootPaths": ["/writer"],
            "updatedAt": 42,
        },
        "other": {"id": "other", "name": "Other", "rootPaths": ["/other"]},
    }
    with closing(sqlite3.connect(database)) as db, db:
        db.execute(
            "CREATE TABLE settings (scope TEXT, key TEXT, value TEXT, "
            "PRIMARY KEY (scope, key))"
        )
        db.executemany(
            "INSERT INTO settings VALUES ('global', ?, ?)",
            [
                ("local-projects", json.dumps(projects)),
                (
                    "app-server-project-id-by-legacy-project-id-by-host",
                    json.dumps({f"local:{home}": {"desktop-writer": "server-writer"}}),
                ),
            ],
        )

    def require_closed() -> None:
        assert not dry_run
        if desktop_open:
            raise RuntimeError("Quit Codex Desktop")

    info = codexo.ProjectIcons(
        project=codexo.AppProject(id="server-writer", name="🧿 writer 🧿", roots=[]),
        chats=[],
        directory=None,
        pyproject="🧿 A writer 🧿",
        readme=None,
        github=None,
    )
    server = codexo.AppServer(StringIO(), StringIO())
    monkeypatch.setattr(codexo, "pinned_project_icons", lambda s: iter([info]))
    monkeypatch.setattr(codexo, "require_desktop_closed", require_closed)
    monkeypatch.setattr("builtins.input", lambda p: pytest.fail("Unexpected prompt"))
    if desktop_open and not dry_run:
        with pytest.raises(RuntimeError, match="Quit Codex Desktop"):
            codexo.fix_icons(server, database, dry_run=dry_run)
    else:
        codexo.fix_icons(server, database, dry_run=dry_run)

    backups = list(home.glob(".codex-global-state.sqlite.backup-*.sqlite"))
    with closing(sqlite3.connect(database)) as db:
        actual = json.loads(
            db.execute(
                "SELECT value FROM settings WHERE key='local-projects'"
            ).fetchone()[0]
        )
    if desktop_open:
        assert actual == projects
        assert backups == []
    else:
        (backup,) = backups
        assert backup.stat().st_mode & 0o777 == 0o600
        with closing(sqlite3.connect(backup)) as db:
            original = json.loads(
                db.execute(
                    "SELECT value FROM settings WHERE key='local-projects'"
                ).fetchone()[0]
            )
        assert original == projects
        assert actual == {
            **projects,
            "desktop-writer": {**projects["desktop-writer"], "name": "🧿 writer 🧿"},
        }


def test_list_by_recent_prints_each_chat_with_its_working_directory_and_utc_update_time(
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
) -> None:
    server = codexo.AppServer(StringIO(), StringIO())
    pages = {
        None: {
            "data": [
                {
                    "id": "showco",
                    "name": "🎪 showco 🎪 (fresh)",
                    "cwd": "/Users/tom/code/showco",
                    "updatedAt": 1796034393,
                    "status": {"type": "idle"},
                }
            ],
            "nextCursor": "older",
        },
        "older": {
            "data": [
                {
                    "id": "other",
                    "cwd": "/Users/tom/code/other",
                    "updatedAt": 1796034392,
                    "status": {"type": "idle"},
                }
            ],
        },
    }

    def request(method: str, params: dict[str, object]) -> dict[str, object]:
        assert method == "thread/list"
        assert params["sortKey"] == "updated_at"
        assert params["archived"] is False
        cursor = params["cursor"]
        assert cursor is None or isinstance(cursor, str)
        return pages[cursor]

    monkeypatch.setattr(server, "request", request)
    monkeypatch.setattr(codexo, "app_server", lambda *a, **k: nullcontext(server))
    monkeypatch.setattr(sys, "argv", ["codexo", "list", "--by-recent"])

    codexo.main()

    latest, older = capsys.readouterr().out.splitlines()
    assert latest == "🎪 showco 🎪 (fresh): /Users/tom/code/showco 2026-11-30T10:26:33Z"
    assert older == "(unnamed): /Users/tom/code/other 2026-11-30T10:26:32Z"


def test_list_follows_sidebar_project_order(
    monkeypatch: pytest.MonkeyPatch, capsys: pytest.CaptureFixture[str]
) -> None:
    server = codexo.AppServer(StringIO(), StringIO())

    def request(method: str, params: dict[str, object]) -> dict[str, object]:
        if method == "project/list":
            assert params["sortKey"] == "position"
            if params["cursor"] is None:
                return {
                    "data": [{"id": "first", "name": "Z project", "roots": []}],
                    "nextCursor": "project-page-2",
                }
            assert params["cursor"] == "project-page-2"
            return {"data": [{"id": "second", "name": "A project", "roots": []}]}
        assert method == "thread/list"
        assert params["sortKey"] == "updated_at"
        assignments = ["second", "first", None, "first"]
        return {
            "data": [
                {
                    "id": str(i),
                    "name": str(i),
                    "projectId": p,
                    "cwd": "/shared",
                    "updatedAt": 1796034393 - i,
                    "status": {"type": "idle"},
                }
                for i, p in enumerate(assignments)
            ]
        }

    monkeypatch.setattr(server, "request", request)
    monkeypatch.setattr(codexo, "app_server", lambda *a, **k: nullcontext(server))
    monkeypatch.setattr(sys, "argv", ["codexo", "list"])

    codexo.main()

    titles = [line.split(":", 1)[0] for line in capsys.readouterr().out.splitlines()]
    assert titles == ["1", "3", "0", "2"]


@pytest.mark.parametrize("flags", [[], ["-v"], ["--verbose"]])
@pytest.mark.parametrize("retire_prompt", [False, True])
def test_retire_picker_only_includes_chat_details_in_verbose_mode(
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    flags: list[str],
    retire_prompt: bool,
) -> None:
    server = codexo.AppServer(StringIO(), StringIO())
    monkeypatch.setattr(
        server,
        "request",
        lambda *a: {
            "data": [
                {
                    "id": "chat-id",
                    "name": "Chat name",
                    "cwd": "/repo",
                    "updatedAt": 0,
                    "status": {},
                }
            ]
        },
    )
    monkeypatch.setattr(codexo, "desktop_server", lambda: nullcontext(server))
    monkeypatch.setattr("builtins.input", lambda p: "1")
    selected: list[tuple[str, bool]] = []
    monkeypatch.setattr(codexo, "replace_chat", lambda s, i, p: selected.append((i, p)))
    monkeypatch.setattr(
        sys,
        "argv",
        [
            "codexo",
            *flags,
            "retire",
            *([] if retire_prompt else ["--no-retire-prompt"]),
        ],
    )
    codexo.main()
    detail = " [chat-id] (/repo)" if flags else ""
    assert capsys.readouterr().out == f"1. Chat name{detail}\n"
    assert selected == [("chat-id", retire_prompt)]


@pytest.mark.parametrize("flag", ["-d", "--dry-run"])
@pytest.mark.parametrize("thread_id", [None, "old-chat-id"])
@pytest.mark.parametrize("retire_prompt", [False, True])
def test_dry_run_prints_operations_without_performing_them(
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    flag: str,
    thread_id: str | None,
    retire_prompt: bool,
) -> None:
    args = ["codexo", flag, "retire"]
    if thread_id is not None:
        args.append(thread_id)
    if not retire_prompt:
        args.append("--no-retire-prompt")
    monkeypatch.setattr(sys, "argv", args)

    def unexpected_operation(*args: object, **kwargs: object) -> None:
        pytest.fail("Dry-run must not start app-server or create files")

    monkeypatch.setattr(codexo.subprocess, "Popen", unexpected_operation)
    monkeypatch.setattr(codexo, "desktop_server", unexpected_operation)
    codexo.main()
    output = capsys.readouterr().out
    assert "no app-server, file, or chat operations" in output
    assert ("thread/list:" in output) == (thread_id is None)
    assert ("thread/resume:" in output) is retire_prompt
    assert ("send no prompt to the retiring chat" in output) is not retire_prompt
    assert (thread_id or "<selected-chat-id>") in output
    for operation in [
        "initialize",
        "initialized",
        "thread/read",
        "handover.md",
        "turn/start",
        "turn/completed",
        "thread/start",
        "thread/name/set",
        "summarize next tasks",
        "thread/archive",
        "disconnect from app-server",
    ]:
        assert operation in output


def test_fix_requires_a_repository_argument(monkeypatch: pytest.MonkeyPatch) -> None:
    monkeypatch.setattr(sys, "argv", ["codexo", "fix"])

    with pytest.raises(SystemExit, match="requires at least one repository argument"):
        codexo.main()


@pytest.mark.parametrize("flag", ["-d", "--dry-run"])
@pytest.mark.parametrize("codex_flags", [[], ["--codex"]])
def test_fix_dry_run_lists_repositories_without_reading_them(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    flag: str,
    codex_flags: list[str],
) -> None:
    for r in ["safer", "tuney"]:
        directory = tmp_path / "code" / r
        directory.mkdir(parents=True)
        (directory / "pyproject.toml").touch()
    monkeypatch.setattr(codexo.Path, "home", lambda: tmp_path)
    monkeypatch.setattr(
        sys, "argv", ["codexo", flag, "fix", *codex_flags, "safer", "tuney"]
    )

    def unexpected_operation(*args: object, **kwargs: object) -> None:
        pytest.fail("Dry-run must not start app-server or read repositories")

    monkeypatch.setattr(codexo.subprocess, "Popen", unexpected_operation)
    monkeypatch.setattr(codexo, "report_repository", unexpected_operation)
    codexo.main()
    output = capsys.readouterr()
    assert "safer:" in output.out
    assert "tuney:" in output.out
    assert "project/list" in output.out
    assert "thread/list" in output.out
    assert output.err == ""


@pytest.mark.parametrize("dry_run", [False, True])
def test_fix_without_codex_reports_partial_repos_and_ignores_non_directories(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    dry_run: bool,
) -> None:
    for r in ["safer", "tuney"]:
        directory = tmp_path / "code" / r
        directory.mkdir(parents=True)
        (directory / "pyproject.toml").write_text(
            '[project]\ndescription = "Local description"\n'
        )
        (directory / "README.md").write_text("# Repository title\n")
    (tmp_path / "code" / "empty").mkdir()
    (tmp_path / "code" / "file").touch()
    legacy = tmp_path / "code" / "legacy"
    legacy.mkdir()
    (legacy / "pyproject.toml").write_text("[tool.old]\n")
    monkeypatch.setattr(codexo.Path, "home", lambda: tmp_path)
    flags = ["-d"] if dry_run else []
    monkeypatch.setattr(
        sys,
        "argv",
        [
            "codexo",
            *flags,
            "fix",
            "--no-codex",
            "missing",
            "safer",
            "empty",
            "file",
            "legacy",
            "tuney",
        ],
    )

    def unexpected_operation(*args: object, **kwargs: object) -> None:
        pytest.fail("Codex must not be interrogated")

    def github_description(
        *args: object, **kwargs: object
    ) -> subprocess.CompletedProcess[str]:
        assert not dry_run
        if str(kwargs["cwd"]).endswith("/legacy"):
            raise subprocess.CalledProcessError(1, ["gh"], stderr="Unknown host")
        return subprocess.CompletedProcess([], 0, "GitHub description\n")

    monkeypatch.setattr(codexo.subprocess, "Popen", unexpected_operation)
    monkeypatch.setattr(codexo, "codex_info", unexpected_operation)
    monkeypatch.setattr(codexo.subprocess, "run", github_description)
    codexo.main()
    output = capsys.readouterr()
    if dry_run:
        assert "safer:" in output.out
        assert "tuney:" in output.out
    else:
        report = tomllib.loads(output.out)
        for r in ["safer", "tuney"]:
            assert report[r]["pyproject"] == "Local description"
            assert report[r]["README"] == "Repository title"
            assert report[r]["github"] == "GitHub description"
            assert "codex" not in report[r]
        assert "legacy" not in report
        assert report["empty"]["github"] == "GitHub description"
    assert "codex" not in output.out.lower()
    assert "missing" not in output.out
    assert "file:" not in output.out
    assert output.err == ""


@pytest.mark.parametrize("failed", ["pyproject", "README", "github", "codex", "all"])
def test_failed_sources_do_not_hide_other_information(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    failed: str,
) -> None:
    monkeypatch.setattr(codexo, "pyproject_description", lambda p: "Local description")
    monkeypatch.setattr(codexo, "readme_heading", lambda p: "README title")
    monkeypatch.setattr(codexo, "github_description", lambda p: "GitHub description")
    monkeypatch.setattr(
        codexo, "codex_info", lambda *a: codexo.CodexInfo(project="Project")
    )
    sources = {
        "pyproject": "pyproject_description",
        "README": "readme_heading",
        "github": "github_description",
        "codex": "codex_info",
    }

    def unavailable(*args: object) -> None:
        raise RuntimeError("Unavailable source")

    for name, function in sources.items():
        if failed in {name, "all"}:
            monkeypatch.setattr(codexo, function, unavailable)
    codexo.report_repository(codexo.AppServer(StringIO(), StringIO()), tmp_path)
    output = capsys.readouterr()
    assert output.err == ""
    if failed == "all":
        assert output.out == ""
    else:
        report = tomllib.loads(output.out)[tmp_path.name]
        assert len(report) == 3
        for name in sources:
            assert (name in report) == (name != failed)


@pytest.mark.parametrize("error", [FileNotFoundError, RuntimeError])
def test_codex_startup_failure_still_reports_other_sources(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    error: type[Exception],
) -> None:
    for r in ["first", "second"]:
        (tmp_path / "code" / r).mkdir(parents=True)
    monkeypatch.setattr(codexo.Path, "home", lambda: tmp_path)
    monkeypatch.setattr(sys, "argv", ["codexo", "fix", "first", "second"])
    monkeypatch.setattr(codexo, "pyproject_description", lambda p: "Local description")
    monkeypatch.setattr(codexo, "readme_heading", lambda p: "README title")
    monkeypatch.setattr(codexo, "github_description", lambda p: "GitHub description")

    def unavailable(*args: object, **kwargs: object) -> None:
        raise error("Codex unavailable")

    monkeypatch.setattr(codexo, "app_server", unavailable)
    codexo.main()
    output = capsys.readouterr()
    report = tomllib.loads(output.out)
    for r in ["first", "second"]:
        assert report[r]["pyproject"] == "Local description"
        assert report[r]["README"] == "README title"
        assert report[r]["github"] == "GitHub description"
        assert "codex" not in report[r]
    assert output.err == ""


@pytest.mark.parametrize(
    "content",
    [
        None,
        b"[tool.old]\n",
        b"[project]\nname = 'old'\n",
        b"project = 1\n",
        b"[project]\ndescription = 1\n",
        b"[project\n",
        b"\xff",
    ],
)
def test_unusable_pyproject_omits_only_pyproject(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    content: bytes | None,
) -> None:
    if content is not None:
        (tmp_path / "pyproject.toml").write_bytes(content)
    (tmp_path / "README.md").write_text("# README title\n")
    monkeypatch.setattr(codexo, "github_description", lambda p: "GitHub description")
    monkeypatch.setattr(
        codexo, "codex_info", lambda *a: codexo.CodexInfo(project="Project")
    )
    server = codexo.AppServer(StringIO(), StringIO())
    codexo.report_repository(server, tmp_path)
    output = capsys.readouterr()
    report = tomllib.loads(output.out)[tmp_path.name]
    assert "pyproject" not in report
    assert report["README"] == "README title"
    assert report["github"] == "GitHub description"
    assert report["codex"]["project"] == "Project"
    assert output.err == ""


def test_github_failure_omits_only_github(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
) -> None:
    (tmp_path / "pyproject.toml").write_text(
        '[project]\ndescription = "Local description"\n'
    )

    def unknown_host(
        command: list[str], **kwargs: object
    ) -> subprocess.CompletedProcess[str]:
        assert command[:3] == ["gh", "repo", "view"]
        assert kwargs["capture_output"] is True
        raise subprocess.CalledProcessError(1, command, stderr="Unknown GitHub host")

    monkeypatch.setattr(codexo.subprocess, "run", unknown_host)
    monkeypatch.setattr(
        codexo, "codex_info", lambda *a: codexo.CodexInfo(project="Project")
    )

    codexo.report_repository(codexo.AppServer(StringIO(), StringIO()), tmp_path)

    output = capsys.readouterr()
    report = tomllib.loads(output.out)[tmp_path.name]
    assert report["pyproject"] == "Local description"
    assert report["codex"]["project"] == "Project"
    assert "github" not in report
    assert output.err == ""


def test_unreadable_local_files_do_not_hide_github(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
) -> None:
    def unreadable(*args: object, **kwargs: object) -> None:
        raise PermissionError("unreadable pyproject.toml")

    monkeypatch.setattr(codexo.Path, "open", unreadable)
    monkeypatch.setattr(codexo, "github_description", lambda p: "GitHub description")
    codexo.report_repository(None, tmp_path)
    output = capsys.readouterr()
    report = tomllib.loads(output.out)[tmp_path.name]
    assert report["github"] == "GitHub description"
    assert "pyproject" not in report
    assert "README" not in report
    assert output.err == ""


@pytest.mark.parametrize("dry_run", [False, True])
def test_fix_silently_ignores_all_invalid_entries(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    dry_run: bool,
) -> None:
    (tmp_path / "code").mkdir()
    (tmp_path / "code" / "file").touch()
    monkeypatch.setattr(codexo.Path, "home", lambda: tmp_path)
    flags = ["-d"] if dry_run else []
    monkeypatch.setattr(sys, "argv", ["codexo", *flags, "fix", "missing", "file"])

    def unexpected_operation(*args: object, **kwargs: object) -> None:
        pytest.fail("Ignored entries must not trigger external operations")

    monkeypatch.setattr(codexo.subprocess, "Popen", unexpected_operation)
    monkeypatch.setattr(codexo.subprocess, "run", unexpected_operation)
    codexo.main()
    output = capsys.readouterr()
    assert output.out == ""
    assert output.err == ""


def test_repository_report_preserves_inconsistent_metadata(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    file_regression: FileRegressionFixture,
) -> None:
    directory = tmp_path / "code" / "safer"
    directory.mkdir(parents=True)
    pyproject = (
        '[project]\nname = "safer"\n'
        'description = "🧿 A safer writer for files and streams 🧿"\n'
    )
    readme = "# 🧿 `safer`: A safer writer 🧿\n\nBody.\n"
    (directory / "pyproject.toml").write_text(pyproject)
    (directory / "README.md").write_text(readme)
    monkeypatch.setattr(codexo.Path, "home", lambda: tmp_path)
    monkeypatch.setattr(
        codexo.subprocess,
        "run",
        lambda *a, **k: codexo.subprocess.CompletedProcess(
            a, 0, "🧷 A safer writer 🧷\n"
        ),
    )
    monkeypatch.setattr(
        codexo, "codex_info", lambda *a: codexo.CodexInfo(project="safer")
    )
    server = codexo.AppServer(StringIO(), StringIO())
    codexo.report_repository(server, directory)
    file_regression.check(capsys.readouterr().out.rstrip() + "\n")
    assert (directory / "pyproject.toml").read_text() == pyproject
    assert (directory / "README.md").read_text() == readme


@pytest.mark.parametrize("readme", [None, "", "Body text.\n## Section\n"])
@pytest.mark.parametrize("directory_name", ["repo", "repo.with spaces"])
def test_missing_readme_heading_omits_readme_and_continues_report(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    capsys: pytest.CaptureFixture[str],
    readme: str | None,
    directory_name: str,
) -> None:
    directory = tmp_path / directory_name
    directory.mkdir()
    (directory / "pyproject.toml").write_text(
        '[project]\ndescription = "Local description"\n'
    )
    if readme is not None:
        (directory / "README.md").write_text(readme)
    monkeypatch.setattr(
        codexo.subprocess,
        "run",
        lambda *a, **k: subprocess.CompletedProcess([], 0, "GitHub description\n"),
    )
    monkeypatch.setattr(
        codexo,
        "codex_info",
        lambda *a: codexo.CodexInfo(project="Codex project", chats=["Codex chat"]),
    )
    server = codexo.AppServer(StringIO(), StringIO())
    codexo.report_repository(server, directory)
    output = capsys.readouterr()
    report = tomllib.loads(output.out)[directory_name]
    assert "README" not in report
    assert report["github"] == "GitHub description"
    assert report["codex"]["project"] == "Codex project"
    assert report["codex"]["chats"] == ["Codex chat"]
    assert 'codex = {project = "Codex project", chats = ["Codex chat"]}' in output.out
    assert output.err == ""


@pytest.mark.parametrize("matches", [0, 1, 2])
def test_codex_info_matches_exact_roots_and_keeps_project_separate_from_chats(
    tmp_path: Path,
    matches: int,
) -> None:
    projects = [
        {
            "id": "other",
            "name": "Other project",
            "roots": [{"path": str(tmp_path / "child")}],
        }
    ]
    selected = [
        {"id": str(i), "name": "Project title", "roots": [{"path": str(tmp_path)}]}
        for i in range(matches)
    ]
    messages = [
        {"id": 1, "result": {"data": projects, "nextCursor": "more-projects"}},
        {"id": 2, "result": {"data": selected}},
        {
            "id": 3,
            "result": {
                "data": [
                    {
                        "id": "a",
                        "name": "First chat",
                        "cwd": str(tmp_path),
                        "updatedAt": 0,
                        "status": {"type": "idle"},
                    }
                ],
                "nextCursor": "more-chats",
            },
        },
        {
            "id": 4,
            "result": {
                "data": [
                    {
                        "id": "b",
                        "name": "Second chat",
                        "cwd": str(tmp_path),
                        "updatedAt": 0,
                        "status": {"type": "idle"},
                    }
                ]
            },
        },
    ]
    writer = StringIO()
    server = codexo.AppServer(
        StringIO("".join(json.dumps(m) + "\n" for m in messages)), writer
    )
    if matches > 1:
        with pytest.raises(RuntimeError, match="Multiple Codex projects"):
            codexo.codex_info(server, tmp_path)
    else:
        info = codexo.codex_info(server, tmp_path)
        assert info.project == ("Project title" if matches else None)
        assert len(info.chats) == 2
        assert info.chats[0] == "First chat"
        assert info.chats[1] == "Second chat"
        for r in map(json.loads, writer.getvalue().splitlines()[2:]):
            assert r["params"]["cwd"] == str(tmp_path)
            assert r["params"]["archived"] is False


def test_turn_retains_events_received_before_start_response() -> None:
    messages = [
        {
            "method": "turn/completed",
            "params": {
                "threadId": "other",
                "turn": {"id": "other", "status": "completed"},
            },
        },
        {
            "method": "item/completed",
            "params": {
                "threadId": "old",
                "turnId": "earlier",
                "item": {"type": "agentMessage", "text": "stale"},
            },
        },
        {
            "method": "item/completed",
            "params": {
                "threadId": "old",
                "turnId": "turn",
                "item": {"type": "agentMessage", "text": "Reading the handover."},
            },
        },
        {
            "method": "item/completed",
            "params": {
                "threadId": "old",
                "turnId": "turn",
                "item": {"type": "agentMessage", "text": "summary"},
            },
        },
        {
            "method": "turn/completed",
            "params": {
                "threadId": "old",
                "turn": {"id": "turn", "status": "completed"},
            },
        },
        {"id": 1, "result": {"turn": {"id": "turn", "status": "inProgress"}}},
    ]
    server = codexo.AppServer(
        StringIO("".join(json.dumps(m) + "\n" for m in messages)), StringIO()
    )
    assert server.run_turn("old", "read") == "summary"


@pytest.mark.parametrize("status", ["failed", "interrupted"])
def test_unsuccessful_turn_is_not_accepted(status: str) -> None:
    messages = [
        {"id": 1, "result": {"turn": {"id": "turn", "status": "inProgress"}}},
        {
            "method": "turn/completed",
            "params": {
                "threadId": "old",
                "turn": {"id": "turn", "status": status},
            },
        },
    ]
    server = codexo.AppServer(
        StringIO("".join(json.dumps(m) + "\n" for m in messages)), StringIO()
    )
    with pytest.raises(RuntimeError, match=status):
        server.run_turn("old", "write")


def test_client_request_fails_instead_of_waiting_forever() -> None:
    writer = StringIO()
    server = codexo.AppServer(
        StringIO(
            json.dumps(
                {"id": "approval", "method": "item/commandExecution/requestApproval"}
            )
            + "\n"
        ),
        writer,
    )
    with pytest.raises(RuntimeError, match="cannot provide approvals"):
        server.request("turn/start", {})
    assert json.loads(writer.getvalue().splitlines()[-1])["error"]["code"] == -32601


@pytest.mark.parametrize(
    "failure",
    [
        None,
        "missing",
        "empty",
        "failed_read",
        "wrong_cwd",
        "busy",
        "pin_failed",
        "unchanged_handover",
    ],
)
@pytest.mark.parametrize("pinned", [False, True])
@pytest.mark.parametrize("retire_prompt", [False, True])
def test_old_chat_is_archived_only_after_handover_and_summary_succeed(
    tmp_path: Path,
    monkeypatch: pytest.MonkeyPatch,
    failure: str | None,
    pinned: bool,
    retire_prompt: bool,
) -> None:
    archived: list[str] = []
    started: list[dict[str, object]] = []
    named: list[dict[str, object]] = []
    turns: list[str] = []
    expected_turns = ["old", "new"] if retire_prompt else ["new"]
    pins = ["first", "old", "last"] if pinned else ["first", "last"]
    handover = tmp_path / "handover.md"
    if failure == "unchanged_handover" or (not retire_prompt and failure != "missing"):
        handover.write_text("" if failure == "empty" else "Existing handover.")

    def request(method: str, params: dict[str, object]) -> dict[str, object]:
        if method in {"thread/read", "thread/resume"}:
            if method == "thread/resume":
                assert retire_prompt
            return {
                "thread": {
                    "id": "old",
                    "name": "Original name",
                    "cwd": str(tmp_path),
                    "updatedAt": 0,
                    "status": {"type": "active" if failure == "busy" else "idle"},
                    "section": {"id": codexo.PINNED_SECTION_ID} if pinned else None,
                }
            }
        if method == "thread/start":
            started.append(params)
            assert turns == expected_turns[:-1] and handover.is_file()
            return {
                "thread": {
                    "id": "new",
                    "cwd": str(
                        tmp_path / "other" if failure == "wrong_cwd" else tmp_path
                    ),
                    "updatedAt": 0,
                    "status": {"type": "idle"},
                }
            }
        if method == "thread/name/set":
            named.append(params)
            return {}
        if method == "thread/section/move":
            assert turns == expected_turns
            assert pinned
            if failure == "pin_failed":
                raise RuntimeError("Pin move failed")
            pins.insert(
                pins.index(str(params["beforeThreadId"])), str(params["threadId"])
            )
            return {}
        assert method == "thread/archive"
        assert turns == expected_turns
        archived.append(str(params["threadId"]))
        if pinned:
            pins.remove("old")
        return {}

    def run_turn(thread_id: str, prompt: str) -> str:
        turns.append(thread_id)
        assert handover.name in prompt
        if thread_id == "old":
            assert retire_prompt
            if failure not in {"missing", "unchanged_handover"}:
                handover.write_text(
                    "" if failure == "empty" else "Hand over this objective."
                )
            return "saved"
        if failure == "failed_read":
            raise RuntimeError("Read turn failed")
        return "The next task is to continue the objective."

    server = codexo.AppServer(StringIO(), StringIO())
    monkeypatch.setattr(server, "request", request)
    monkeypatch.setattr(server, "run_turn", run_turn)
    if (
        failure is None
        or (failure == "pin_failed" and not pinned)
        or (failure == "unchanged_handover" and not retire_prompt)
    ):
        assert codexo.replace_chat(server, "old", retire_prompt) == "new"
        assert turns == expected_turns
        assert archived == ["old"]
        assert started == [{"cwd": str(tmp_path)}]
        assert named == [{"threadId": "new", "name": "Original name"}]
        assert pins == (["first", "new", "last"] if pinned else ["first", "last"])
    else:
        with pytest.raises((RuntimeError, codexo.ValidationError)):
            codexo.replace_chat(server, "old", retire_prompt)
        assert not archived
        assert pins == (["first", "old", "last"] if pinned else ["first", "last"])
