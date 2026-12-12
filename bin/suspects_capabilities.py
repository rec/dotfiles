"""Source evidence for portable scores and effects, without importing hosts."""

import ast
import re


def capabilities(
    packages: dict[str, dict[str, str]], heads: dict[str, str], rust: str
) -> str:
    portable = packages["ufor"]
    scores = variants(ast.parse(portable["ufor/score_types.py"]), "ScoreValue")
    rows = {s: {k: {} for k in OPERATIONS} for s in scores}
    for project, files in packages.items():
        if project == "ufor":
            continue
        for path, source in sorted(files.items()):
            if "ufor" not in source:
                continue
            for score, role, line in references(ast.parse(source), scores):
                rows[score][role].setdefault(
                    project,
                    f"[{project}](https://github.com/rec/{project}/blob/"
                    f"{heads[project]}/{path}#L{line})",
                )
    lines = [
        "# The unusual suspects: portable scores and effects",
        "",
        "Regenerate both reports with `uv run --no-sync bin/suspects.py` in dotfiles.",
        "See the [revision table](suspects-dependencies.md"
        "#snapshot-and-affected-consumers) for the local origin/main snapshots.",
        "",
        *examples(),
        "## Score consumers",
        "",
        "Each link shows one example. Author means a constructor call.",
        "Other columns group uFor type references by enclosing function name.",
        "Annotations count. Generic dispatch, indirect imports and native code",
        "can be missed. A blank means no matching evidence. These are leads for",
        "conformance checks. They do not prove runtime support.",
        "",
        "| uFor type | " + " | ".join(OPERATIONS) + " |",
        "|---" * (len(OPERATIONS) + 1) + "|",
    ]
    for score, roles in rows.items():
        lines.append(
            f"| {score} | "
            + " | ".join(", ".join(r.values()) for r in roles.values())
            + " |"
        )
    lines.extend(audio_table(portable["ufor/audio_effects.py"], packages["enge"], rust))
    lines.extend(
        lighting_table(
            portable["ufor/effects.py"], packages["lyte"]["lyte/animate/build.py"]
        )
    )
    return "\n".join(lines) + "\n"


def examples() -> list[str]:
    lines = [
        "## Checked examples",
        "",
        "These runs used the revisions below. Regenerating the source tables",
        "does not rerun them. See [the commands](suspects-conformance.md) to",
        "repeat a check and record the revisions printed by pytest.",
        "",
        "| Source reference | Passing example | Tested revisions | Known limitation |",
        "|---|---|---|---|",
    ]
    for name, project, path, test, revisions, limit in EXAMPLES:
        head = revisions[project]
        pins = ", ".join(f"{p} `{r}`" for p, r in revisions.items())
        source = f"https://github.com/rec/{project}/blob/{head}/{project}/{path}"
        lines.append(
            f"| [{project}/{path}]({source}) | [{name}](../conformance/{test}.py)"
            f" | {pins} | {limit} |"
        )
    return [*lines, ""]


def variants(tree: ast.Module, name: str) -> list[str]:
    for node in tree.body:
        if (
            isinstance(node, ast.Assign)
            and ast.unparse(node.targets[0]) == name
            and isinstance(node.value, ast.Subscript)
            and isinstance(node.value.slice, ast.Tuple)
        ):
            return sorted(ast.unparse(node.value.slice.elts[0]).split(" | "))
    raise ValueError(f"Cannot find annotated union {name}")


def references(tree: ast.Module, scores: list[str]) -> list[tuple[str, str, int]]:
    symbols = {}
    modules = set()
    for node in ast.walk(tree):
        if isinstance(node, ast.ImportFrom) and not node.level and node.module:
            if node.module == "ufor":
                modules.update(i.asname or i.name for i in node.names)
            elif node.module.startswith("ufor."):
                symbols.update(
                    {i.asname or i.name: i.name for i in node.names if i.name in scores}
                )
    parents = {c: n for n in ast.walk(tree) for c in ast.iter_child_nodes(n)}
    result = []
    for node in parents:
        if not isinstance(node, (ast.Name, ast.Attribute)):
            continue
        if isinstance(node, ast.Name) and node.id in symbols:
            score = symbols[node.id]
        elif (
            isinstance(node, ast.Attribute)
            and node.attr in scores
            and isinstance(node.value, ast.Name)
            and node.value.id in modules
        ):
            score = node.attr
        else:
            continue
        parent = parents[node]
        role = "Other"
        if isinstance(parent, ast.Call) and parent.func is node:
            role = "Author"
        else:
            while parent in parents:
                if isinstance(parent, ast.FunctionDef):
                    role = next(
                        (
                            k
                            for k, v in OPERATIONS.items()
                            if any(w in parent.name.lower() for w in v)
                        ),
                        role,
                    )
                    break
                parent = parents[parent]
        result.append((score, role, node.lineno))
    return result


def audio_table(source: str, enge: dict[str, str], rust: str) -> list[str]:
    tree = ast.parse(source)
    engine = ast.parse(enge["enge/effects.py"])
    funcs = {n.name: n for n in ast.walk(engine) if isinstance(n, ast.FunctionDef)}
    validate = next(
        n
        for n in tree.body
        if isinstance(n, ast.FunctionDef) and n.name == "validate_parameter"
    )
    native = native_kinds(funcs["native_live_graph"])
    dispatch = rust.split("match self.kinds[node] {", 1)[1].split("\n            }", 1)[
        0
    ]
    arms = rust_arms(dispatch)
    lines = [
        "",
        "## Audio processors",
        "",
        "Every row comes from uFor’s Processor union. Preparation and Python columns",
        "show explicit class references in enge’s prepare and _processor_frame.",
        "Rust lists native_live_graph IDs matched to process_nodes arms. State shows",
        "class references in effect_snapshot.py or restore. Automation shows special",
        "validation in uFor’s validate_parameter, including restrictions. Generic",
        "handling may apply to blank cells. Check actual controls before use.",
        "",
        "| Processor | Preparation | Python | Rust | State | Automation |",
        "|---|---|---|---|---|---|",
    ]
    state = enge["enge/effect_snapshot.py"] + "\n" + ast.unparse(funcs["restore"])
    for name in variants(tree, "Processor"):
        kind = native.get(name)
        arm = ""
        if kind is not None:
            arm = str(kind) if kind in arms else f"{kind} (no explicit arm)"
            if (
                kind not in arms
                and name == "Crossfader"
                and "self.crossfader_laws"
                in dispatch.rpartition("                _ => {")[2]
            ):
                arm = f"{kind} (default arm)"
        fields = [
            name,
            evidence(funcs["prepare"], name),
            evidence(funcs["_processor_frame"], name),
            arm,
            "specific" if re.search(rf"\b{name}\b", state) else "",
            "fixed"
            if name == "PitchTracker"
            and "pitch tracker parameters are fixed" in ast.unparse(validate)
            else evidence(validate, name),
        ]
        lines.append("| " + " | ".join(fields) + " |")
    return lines


def evidence(node: ast.AST, name: str) -> str:
    return (
        "specific"
        if any(
            isinstance(n, ast.Name)
            and n.id == name
            or isinstance(n, ast.Attribute)
            and n.attr == name
            for n in ast.walk(node)
        )
        else ""
    )


def native_kinds(function: ast.FunctionDef) -> dict[str, int]:
    result = {}
    for branch in ast.walk(function):
        if not isinstance(branch, ast.If):
            continue
        for statement in branch.body:
            if (
                not isinstance(statement, ast.Expr)
                or not isinstance(statement.value, ast.Call)
                or ast.unparse(statement.value.func) != "kinds.append"
            ):
                continue
            value = statement.value.args[0]
            names = [
                n.attr
                for n in ast.walk(branch.test)
                if isinstance(n, ast.Attribute)
                and ast.unparse(n.value) == "audio_effects"
            ]
            for name in names:
                number = value
                if isinstance(value, ast.IfExp):
                    number = value.body if evidence(value.test, name) else value.orelse
                if isinstance(number, ast.Constant) and isinstance(number.value, int):
                    result[name] = number.value
    return result


def rust_arms(dispatch: str) -> set[int]:
    return {
        int(i)
        for a in re.findall(r"^ {16}(\d[0-9 |]*) =>", dispatch, re.MULTILINE)
        for i in a.split("|")
    }


def lighting_table(source: str, build: str) -> list[str]:
    tree = ast.parse(source)
    classes = {n.name: n for n in tree.body if isinstance(n, ast.ClassDef)}
    registry = next(
        n.value
        for n in ast.parse(build).body
        if isinstance(n, ast.AnnAssign)
        and ast.unparse(n.target) == "EFFECT_RENDERERS"
        and isinstance(n.value, ast.Dict)
    )
    renderers = {
        ast.literal_eval(k): ast.unparse(v)
        for k, v in zip(registry.keys, registry.values, strict=True)
        if k
    }
    lines = [
        "",
        "## Lighting catalogue",
        "",
        "Defaults from uFor and matching lyte EFFECT_RENDERERS entries.",
        "A renderer entry does not establish device compatibility.",
        "",
        "| Effect | Family | Renderer | Parameters and defaults |",
        "|---|---|---|---|",
    ]
    for name in variants(tree, "EffectValue"):
        base = ast.unparse(classes[name].bases[0])
        fields = {
            ast.unparse(n.target): n.value
            for c in (base, name)
            for n in classes[c].body
            if isinstance(n, ast.AnnAssign)
        }
        key = ast.literal_eval(fields.pop("effect") or "")
        family = ast.literal_eval(fields.pop("family") or "")
        params = []
        for field, value in fields.items():
            if isinstance(value, ast.Call) and ast.unparse(value.func) == "Field":
                value = next(
                    (
                        k.value
                        for k in value.keywords
                        if k.arg in {"default", "default_factory"}
                    ),
                    next(iter(value.args), None),
                )
            if isinstance(value, ast.Lambda):
                value = value.body
            default = ast.unparse(value).replace("|", "&#124;") if value else "required"
            params.append(f"`{field}={default}`")
        lines.append(
            f"| {key} | {family} | {renderers.pop(key, 'MISSING')} | "
            f"{', '.join(params)} |"
        )
    lines.extend(f"| {k} | Undeclared | {v} | |" for k, v in sorted(renderers.items()))
    return lines


OPERATIONS = {
    "Author": (),
    "Read": ("read", "load", "parse", "decode", "import"),
    "Prepare": ("prepare", "compile", "resolve", "build"),
    "Render": ("render", "play", "perform", "run", "process"),
    "Export": ("export", "write", "save", "encode", "dump"),
    "Other": (),
}

RENDER = {
    "cntrl": "72d2da03",
    "safaz": "aa3b9c2f",
    "middy": "145a4808",
    "enge": "eb72a28",
    "envelfo": "1395d15a",
    "ufor": "df97aa73",
    "baccy": "890aa66c",
    "reccy": "7aef624a",
}

EXAMPLES = [
    (
        "Fifth, transposition and register limits",
        "arpeg",
        "ports.py",
        "tuning",
        {
            "tuney": "7ff601c3",
            "arpeg": "c7b94fe0",
            "middy": "145a4808",
            "ufor": "71db4e42",
            "reccy": "7aef624a",
        },
        "Two periods and a single upper boundary. No hardware tuning.",
    ),
    (
        "SFZ warning, overlapping attacks and oldest release",
        "safaz",
        "model.py",
        "controller",
        RENDER,
        "One synthetic region. The ignored opcode makes the import incomplete.",
    ),
    (
        "Modulated gain across release",
        "enge",
        "effects.py",
        "controller",
        RENDER,
        "One modulation route. Other processors may retain different state.",
    ),
    (
        "Archived render and delivery measurements",
        "enge",
        "delivery.py",
        "controller",
        RENDER,
        "Peak and loudness alone cannot establish waveform equality.",
    ),
]
