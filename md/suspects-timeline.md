# Performance timeline

[Example output](../bin/timeline_example/test_elapsed_pause_and_incidents_share_only_measured_time.txt)
combines a recording start, slide pause, showCo incident and slide resume.
The broadcast stays on its own clock because its UTC origin is unknown.
The example uses synthetic events and uFor's conformance inputs.

Run from dotfiles with a populated non-editable showCo environment.
The report uses showCo’s locked dependencies, including the shared
uFor observation types. It leaves the environment unchanged.

```sh
uv run --project ../showco --no-sync \
  bin/suspects_timeline.py --journals session/session-record.jsonl \
  --incidents incidents.json --slides run.json \
  --slides-zero 2026-01-01T10:00:00Z --broadcast programme.toml
```

Supply only the files for the performance. All inputs are optional, but the
report needs some observations. Provide continued journals in order after
`--journals`. The reader uses recs' journal parser, showCo's incident history,
slyde's version 1 run format and uFor's broadcast score with an aired run.
A broadcast JSON document can also be supplied. The report goes to stdout.
Review incident text and local filenames before sharing a report.

- Give `--slides-zero` or `--broadcast-zero` only with evidence for tick zero
  on that clock. Without that measurement the report preserves native order,
  tick and ordinal in a separate section.
- The report uses elapsed slide ticks for ordering. Playback ticks remain
  visible across pauses and seeks. UTC offsets are mandatory for wall time.
  The display rounds once to microseconds using the rational timebase.
  Equal timestamps cannot establish causality between hosts.
- Clock pairs, uncertainty and gaps remain evidence in their own coordinates.
  No drift correction, clock reset interpolation or recording alignment is
  guessed. The report surfaces journal diagnostics and dropped slide events.
- Use only the relevant showCo history. It can contain earlier shows and
  retains at most 100 incidents. The report cannot infer events outside it.
  Broadcast delivery requires an actual aired entry.

## Read a restored show

Run `uv build --wheel` in baccy, uFor and reccy first. From dotfiles,
use the built wheels with showCo. Substitute your wheel filenames if
the versions have changed.

```sh
uv run --project ../showco --frozen --no-editable \
  --with ../baccy/dist/baccy-0.2.0-py3-none-any.whl \
  --with ../ufor/dist/ufor-0.3.1-py3-none-any.whl \
  --with ../reccy/dist/reccy-0.2.2-py3-none-any.whl \
  bin/suspects_timeline.py --archive restored
```

The reader calls baccy verification before using any host files. A
changed payload stops the report. Incomplete inputs are listed beside
the available evidence. A measured slyde `unix_ns` anchor maps elapsed
ticks to nanoseconds since the Unix epoch. Other session clocks retain
their own coordinates. Without an anchor the events stay in local order.
The system clock measurement does not establish synchronization between
computers.

To reproduce the [example](../bin/timeline_example.py) from sibling checkouts
of dotfiles, showCo, slyde, baccy and recs, run

```sh
uv run --project ../showco --frozen --no-editable --with simpleeval \
  python -m pytest -q -o "pythonpath=../slyde ../baccy ../recs ../showco" bin/timeline_example.py
```

See also the [archive study](suspects-performance-package.md) and
[conformance examples](suspects-conformance.md).
