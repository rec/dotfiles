"""Generate the unusual suspects reports from local origin/main snapshots."""

import ast
import subprocess
import tomllib
from functools import cache
from io import BytesIO
from pathlib import Path
from urllib.parse import urlsplit
from zipfile import ZipFile

import tyro
from packaging.requirements import Requirement
from pydantic import BaseModel
from suspects_capabilities import capabilities


class Reports(BaseModel, frozen=True):
    root: Path = Path(__file__).resolve().parents[2]
    """Directory containing the sibling repositories."""


class Dependency(BaseModel, frozen=True):
    consumer: str
    provider: str
    scope: str
    revision: str = ""
    location: str = ""


def main() -> None:
    root = tyro.cli(Reports).root
    heads = {p: git(root / p, "rev-parse", "origin/main").strip() for p in PROJECTS}
    output = Path(__file__).resolve().parents[1] / "md"
    report = dependencies(root, heads)
    packages = {p: sources(root / p, h) for p, h in heads.items()}
    rust = git(root / "enge", "show", f"{heads['enge']}:src/effects/runtime.rs")
    matrix = capabilities(packages, heads, rust)
    (output / "suspects-dependencies.md").write_text(report, encoding="utf-8")
    (output / "suspects-capabilities.md").write_text(matrix, encoding="utf-8")


def git(repo: Path, *args: str) -> str:
    return subprocess.check_output(["git", *args], cwd=repo, text=True)


def read_locks(name: str, manifest: str, uv: str, cargo: str) -> list[Dependency]:
    project = tomllib.loads(manifest)
    direct = {Requirement(d).name for d in project["project"].get("dependencies", [])}
    groups = project.get("dependency-groups", {})
    optional = project["project"].get("optional-dependencies", {})
    scopes = {
        Requirement(d).name: group
        for group, items in (groups | optional).items()
        for d in items
        if isinstance(d, str)
    }
    result = []
    for package in tomllib.loads(uv)["package"]:
        provider = package["name"]
        if provider == name or provider not in PROJECTS:
            continue
        source = package["source"]
        scope = "runtime" if provider in direct else scopes.get(provider, "transitive")
        result.append(
            Dependency(
                consumer=name,
                provider=provider,
                scope=f"Python {scope}",
                revision=urlsplit(source.get("git", "")).fragment,
                location=source.get("directory", package["version"]),
            )
        )
    for package in tomllib.loads(cargo).get("package", []):
        source = urlsplit(package.get("source", ""))
        provider = Path(source.path).stem
        if source.scheme.startswith("git+") and provider in PROJECTS:
            result.append(
                Dependency(
                    consumer=name,
                    provider=provider,
                    scope=f"Rust {package['name']}",
                    revision=source.fragment,
                )
            )
    return result


def local_checkout(path: Path) -> str:
    """Identify a local source without mistaking a parent repo for the package."""
    if not (path / ".git").exists():
        return "local path, revision unknown"
    try:
        revision = git(path, "rev-parse", "HEAD").strip()
        dirty = git(path, "status", "--porcelain")
    except (OSError, subprocess.CalledProcessError):
        return "local path, revision unknown"
    return f"local {revision[:8]}, {'dirty' if dirty else 'clean'}"


def dependencies(root: Path, heads: dict[str, str]) -> str:
    lines = [
        "# The unusual suspects: dependency and compatibility report",
        "",
        "Regenerate in dotfiles with `uv run --no-sync bin/suspects.py` after",
        "fetching the sibling repositories. Reads local `origin/main` snapshots.",
        "Python scope comes from the manifest. Both lockfiles include transitive",
        "dependencies. A revision match alone does not establish compatibility.",
        "",
        "| Consumer | Dependency | Scope | Locked | Current | Revision comparison |",
        "|---|---|---|---|---|---|",
    ]
    edges = []
    for name, head in heads.items():
        repo = root / name
        files = git(repo, "ls-tree", "--name-only", head).splitlines()
        edges.extend(
            read_locks(
                name,
                git(repo, "show", f"{head}:pyproject.toml"),
                git(repo, "show", f"{head}:uv.lock"),
                git(repo, "show", f"{head}:Cargo.lock")
                if "Cargo.lock" in files
                else "",
            )
        )
    for edge in sorted(edges, key=lambda e: (e.consumer, e.provider, e.scope)):
        current = heads[edge.provider]
        locked = edge.revision
        comparison = "registry"
        if locked:
            comparison = compare(root / edge.provider, locked, current)
        elif edge.location.startswith("."):
            comparison = local_checkout(root / edge.consumer / edge.location)
        lines.append(
            f"| {PROJECTS[edge.consumer]} | {PROJECTS[edge.provider]} | {edge.scope} "
            f"| `{locked[:8] or edge.location}` | `{current[:8]}` | {comparison} |"
        )
    lines.extend(["", "## Different revisions within one consumer", ""])
    pins: dict[tuple[str, str], set[str]] = {}
    for edge in edges:
        if edge.revision:
            pins.setdefault((edge.consumer, edge.provider), set()).add(edge.revision)
    mixed = sorted(k for k, v in pins.items() if len(v) > 1)
    lines.extend(
        [f"- {c} uses multiple revisions of {p}." for c, p in mixed] or ["None."]
    )
    lines.extend(
        [
            "",
            "## Python API changes to check",
            "",
            "For direct imports, compare top-level Python definitions",
            "and annotated class fields at the locked and current revisions. A missing",
            "definition or changed field needs review. This scan excludes dynamic",
            "imports, unavailable history, inherited fields and native extensions.",
            "New names may be absent from older releases. Check unresolved",
            "re-exports by importing the consumer in the target environment.",
            "",
        ]
    )
    findings = []
    for edge in edges:
        if edge.scope.startswith("Python") and edge.revision:
            findings.extend(api_changes(root, heads, edge))
    lines.extend(
        sorted(set(findings)) or ["No changes detected in the scanned definitions."]
    )
    lines.extend(
        [
            "",
            "## Snapshot and affected consumers",
            "",
            "| Project | Revision | Present in these lockfiles |",
            "|---|---|---|",
        ]
    )
    for name, head in heads.items():
        consumers = sorted({e.consumer for e in edges if e.provider == name})
        lines.append(
            f"| {PROJECTS[name]} | `{head[:8]}` | {', '.join(consumers) or '-'} |"
        )
    return "\n".join(lines) + "\n"


@cache
def compare(repo: Path, locked: str, current: str) -> str:
    if locked == current:
        return "same"
    result = subprocess.run(
        ["git", "rev-list", "--left-right", "--count", f"{locked}...{current}"],
        cwd=repo,
        capture_output=True,
        text=True,
    )
    if result.returncode:
        return "history unavailable"
    ahead, behind = map(int, result.stdout.split())
    return f"{behind} behind" + (f", {ahead} ahead" if ahead else "")


def definitions(source: str) -> dict[str, dict[str, str]]:
    result = {}
    for node in ast.parse(source).body:
        if isinstance(node, ast.ClassDef):
            result[node.name] = {
                f.target.id: ast.unparse(f)
                for f in node.body
                if isinstance(f, ast.AnnAssign)
                and isinstance(f.target, ast.Name)
                and not f.target.id.startswith("_")
            }
        elif isinstance(node, ast.FunctionDef):
            result[node.name] = {}
    return result


@cache
def sources(repo: Path, revision: str) -> dict[str, str]:
    """Read the package in one Git operation without disturbing the checkout."""
    data = subprocess.check_output(
        ["git", "archive", "--format=zip", revision, "--", f"{repo.name}/*.py"],
        cwd=repo,
    )
    with ZipFile(BytesIO(data)) as archive:
        return {
            p: archive.read(p).decode() for p in archive.namelist() if p.endswith(".py")
        }


@cache
def module_definitions(
    repo: Path, revision: str, path: str
) -> dict[str, dict[str, str] | None]:
    files = sources(repo, revision)
    prefix = path.removesuffix(".py")
    source = files.get(path, files.get(prefix + "/__init__.py", ""))
    result: dict[str, dict[str, str] | None] = dict(definitions(source))
    for filename in files:
        if filename.startswith(prefix + "/"):
            child = filename.removeprefix(prefix + "/").removesuffix(".py")
            if "/" not in child:
                result.setdefault(child, {})
    for node in ast.parse(source).body:
        if isinstance(node, ast.ImportFrom):
            for item in node.names:
                result.setdefault(item.asname or item.name, None)
    return result


@cache
def imports(repo: Path, head: str) -> dict[str, list[ast.ImportFrom]]:
    result = {}
    for path, source in sources(repo, head).items():
        tree = ast.parse(source, filename=path)
        result[path] = [n for n in ast.walk(tree) if isinstance(n, ast.ImportFrom)]
    return result


def api_changes(root: Path, heads: dict[str, str], edge: Dependency) -> list[str]:
    name, provider = edge.consumer, edge.provider
    repo = root / provider
    current = heads[provider]
    if compare(repo, edge.revision, current) in {"same", "history unavailable"}:
        return []
    findings = []
    for path, nodes in imports(root / name, heads[name]).items():
        for node in nodes:
            if node.level or not node.module or node.module.split(".")[0] != provider:
                continue
            module = node.module.replace(".", "/") + ".py"
            old = module_definitions(repo, edge.revision, module)
            new = module_definitions(repo, current, module)
            for item in node.names:
                symbol = item.name
                before, after = old.get(symbol), new.get(symbol)
                if symbol not in old and symbol not in new:
                    continue
                if (symbol in old and before is None) or (
                    symbol in new and after is None
                ):
                    detail = "unresolved re-export, check import"
                elif before is None:
                    detail = "absent from locked definitions"
                elif after is None:
                    detail = "definition removed"
                elif before == after:
                    continue
                else:
                    fields = before.keys() | after.keys()
                    changed = sorted(f for f in fields if before.get(f) != after.get(f))
                    detail = "fields changed: " + ", ".join(changed)
                findings.append(
                    f"- `{path}:{node.lineno}` imports "
                    f"`{node.module}.{symbol}` ({detail})."
                )
    return findings


PROJECTS = {
    "arpeg": "🧬 arpeg",
    "baccy": "💾 baccy",
    "cntrl": "🤖 cntrl",
    "dvice": "🔌 dvice",
    "enge": "🚂 enge",
    "envelfo": "〰️ enveLFO",
    "lyte": "🧚 lyte",
    "middy": "🐶 middy",
    "nmr": "nmr",
    "reccy": "🟥 reccy",
    "recs": "🎙 recs",
    "safaz": "🍃 safaz",
    "showco": "🎪 showCo",
    "slyde": "🖼️ slyde",
    "streamo": "🚰 streamO",
    "tinkly": "🎄 tinkly",
    "tuney": "🎶 tuney",
    "ufor": "🛸 uFor",
}


if __name__ == "__main__":
    main()
