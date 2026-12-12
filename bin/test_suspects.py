from suspects import read_locks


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
    assert (rust.provider, rust.revision) == ("ufor", "ghi")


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
