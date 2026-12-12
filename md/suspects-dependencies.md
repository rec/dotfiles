# The unusual suspects: dependency and compatibility report

Regenerate in dotfiles with `uv run --no-sync bin/suspects.py` after
fetching the sibling repositories. Reads local `origin/main` snapshots.
Python scope comes from the manifest. Both lockfiles include transitive
dependencies. A revision match alone does not establish compatibility.

| Consumer | Dependency | Scope | Locked | Current | Revision comparison |
|---|---|---|---|---|---|
| 🧬 arpeg | 〰️ enveLFO | Python envelfo | `c287217a` | `4291a573` | 35 behind |
| 🧬 arpeg | 〰️ enveLFO | Rust engelfo | `2ce2778e` | `4291a573` | 31 behind |
| 🧬 arpeg | 🐶 middy | Python midi | `a184f4ae` | `a184f4ae` | same |
| 🧬 arpeg | 🐶 middy | Rust middy | `a184f4ae` | `a184f4ae` | same |
| 🧬 arpeg | 🐶 middy | Rust middy-pitch | `a184f4ae` | `a184f4ae` | same |
| 🧬 arpeg | 🟥 reccy | Python dev | `878920ff` | `2ff5f1aa` | 30 behind, 11 ahead |
| 🧬 arpeg | 🛸 uFor | Python runtime | `1f08d075` | `1f08d075` | same |
| 🧬 arpeg | 🛸 uFor | Rust ufor | `6491c288` | `1f08d075` | 417 behind, 122 ahead |
| 💾 baccy | 🟥 reccy | Python runtime | `../reccy` | `2ff5f1aa` | local path |
| 💾 baccy | 🛸 uFor | Python runtime | `4e8b2629` | `1f08d075` | 1 behind |
| 🤖 cntrl | 🐶 middy | Python emulator | `a78ac236` | `a184f4ae` | 82 behind, 3 ahead |
| 🤖 cntrl | 🟥 reccy | Python runtime | `a2bbdc5d` | `2ff5f1aa` | 30 behind, 9 ahead |
| 🔌 dvice | 🟥 reccy | Python dev | `a140875b` | `2ff5f1aa` | 20 behind |
| 🚂 enge | 〰️ enveLFO | Python runtime | `1395d15a` | `4291a573` | 8 behind |
| 🚂 enge | 〰️ enveLFO | Rust engelfo | `1395d15a` | `4291a573` | 8 behind |
| 🚂 enge | 🐶 middy | Python runtime | `145a4808` | `a184f4ae` | 11 behind |
| 🚂 enge | 🟥 reccy | Python runtime | `a140875b` | `2ff5f1aa` | 20 behind |
| 🚂 enge | 🛸 uFor | Python runtime | `71db4e42` | `1f08d075` | 2 behind |
| 🚂 enge | 🛸 uFor | Rust ufor | `71db4e42` | `1f08d075` | 2 behind |
| 〰️ enveLFO | 🐶 middy | Python midi | `de70dfaf` | `a184f4ae` | 15 behind |
| 〰️ enveLFO | 🐶 middy | Rust middy | `de70dfaf` | `a184f4ae` | 15 behind |
| 〰️ enveLFO | 🟥 reccy | Python dev | `b44b6438` | `2ff5f1aa` | history unavailable |
| 〰️ enveLFO | 🛸 uFor | Python runtime | `26a19b62` | `1f08d075` | 417 behind, 358 ahead |
| 🧚 lyte | 🐶 middy | Python runtime | `a184f4ae` | `a184f4ae` | same |
| 🧚 lyte | 🟥 reccy | Python runtime | `a140875b` | `2ff5f1aa` | 20 behind |
| 🧚 lyte | 🎄 tinkly | Python runtime | `73757b37` | `07d28a2a` | 1 behind |
| 🧚 lyte | 🛸 uFor | Python runtime | `1f08d075` | `1f08d075` | same |
| 🐶 middy | 🟥 reccy | Python runtime | `ff454477` | `2ff5f1aa` | 19 behind |
| 🐶 middy | 🛸 uFor | Python runtime | `851b9010` | `1f08d075` | 417 behind, 257 ahead |
| 🎙 recs | 🔌 dvice | Python runtime | `d9fabcb9` | `d9fabcb9` | same |
| 🎙 recs | 🟥 reccy | Python runtime | `f6c94ed1` | `2ff5f1aa` | 14 behind |
| 🎙 recs | 🛸 uFor | Python runtime | `4e8b2629` | `1f08d075` | 1 behind |
| 🍃 safaz | 🚂 enge | Python reference | `6224c5b4` | `79bcd3dd` | 40 behind |
| 🍃 safaz | 〰️ enveLFO | Python dev | `1395d15a` | `4291a573` | 8 behind |
| 🍃 safaz | 🐶 middy | Python transitive | `145a4808` | `a184f4ae` | 11 behind |
| 🍃 safaz | 🟥 reccy | Python runtime | `19aeda30` | `2ff5f1aa` | 12 behind |
| 🍃 safaz | 🛸 uFor | Python runtime | `1762369f` | `1f08d075` | 9 behind |
| 🎪 showCo | 🔌 dvice | Python transitive | `661155cf` | `d9fabcb9` | 3 behind |
| 🎪 showCo | 🟥 reccy | Python runtime | `f6c94ed1` | `2ff5f1aa` | 14 behind |
| 🎪 showCo | 🎙 recs | Python runtime | `c21c2848` | `09279796` | 11 behind |
| 🎪 showCo | 🚰 streamO | Python runtime | `675e0c1f` | `fdaed4f0` | 5 behind |
| 🎪 showCo | 🛸 uFor | Python runtime | `1f08d075` | `1f08d075` | same |
| 🖼️ slyde | 🟥 reccy | Python runtime | `deeaf9e1` | `2ff5f1aa` | 16 behind |
| 🖼️ slyde | 🛸 uFor | Python runtime | `4e8b2629` | `1f08d075` | 1 behind |
| 🚰 streamO | 🔌 dvice | Python transitive | `e2431754` | `d9fabcb9` | 7 behind |
| 🚰 streamO | 🟥 reccy | Python runtime | `a140875b` | `2ff5f1aa` | 20 behind |
| 🚰 streamO | 🎙 recs | Python runtime | `626dfc7e` | `09279796` | 34 behind |
| 🚰 streamO | 🛸 uFor | Python transitive | `2d3378a8` | `1f08d075` | 476 behind, 12 ahead |
| 🎄 tinkly | 🟥 reccy | Python dev | `a140875b` | `2ff5f1aa` | 20 behind |
| 🎶 tuney | 🚂 enge | Python runtime | `cb1c4c17` | `79bcd3dd` | 11 behind |
| 🎶 tuney | 〰️ enveLFO | Python transitive | `1395d15a` | `4291a573` | 8 behind |
| 🎶 tuney | 🐶 middy | Python runtime | `145a4808` | `a184f4ae` | 11 behind |
| 🎶 tuney | 🟥 reccy | Python runtime | `e23e4261` | `2ff5f1aa` | history unavailable |
| 🎶 tuney | 🛸 uFor | Python runtime | `71db4e42` | `1f08d075` | 2 behind |
| 🛸 uFor | 🟥 reccy | Python runtime | `2ff5f1aa` | `2ff5f1aa` | same |

## Different revisions within one consumer

- arpeg uses multiple revisions of envelfo.
- arpeg uses multiple revisions of ufor.

## Python API changes to check

For direct imports, compare top-level Python definitions
and annotated class fields at the locked and current revisions. A missing
definition or changed field needs review. This scan excludes dynamic
imports, unavailable history, inherited fields and native extensions.
Run consumer tests to
verify behavior.

- `enge/sampler.py:11` imports `envelfo.callback_envelope.CallbackEnvelopeState` (fields changed: duration, elapsed, entry, target, value).
- `enge/synth.py:13` imports `envelfo.callback_envelope.CallbackEnvelopeState` (fields changed: duration, elapsed, entry, target, value).
- `safaz/compiler.py:31` imports `ufor.samples.instrument.SampleInstrument` (fields changed: maximum_grains).
- `safaz/compiler.py:31` imports `ufor.samples.instrument.SampleSlot` (fields changed: preserve_attack_frames, stretch_beats).
- `safaz/compiler.py:41` imports `ufor.samples.onset.OnsetGrid` (fields changed: offset_beats, period_beats).
- `safaz/effect_buses.py:8` imports `ufor.samples.instrument.SampleSlot` (fields changed: preserve_attack_frames, stretch_beats).
- `safaz/exporter.py:23` imports `ufor.samples.onset.OnsetGrid` (fields changed: offset_beats, period_beats).

## Snapshot and affected consumers

| Project | Revision | Present in these lockfiles |
|---|---|---|
| 🧬 arpeg | `4dda703b` | - |
| 💾 baccy | `6a7d5558` | - |
| 🤖 cntrl | `4f9a0d13` | - |
| 🔌 dvice | `d9fabcb9` | recs, showco, streamo |
| 🚂 enge | `79bcd3dd` | safaz, tuney |
| 〰️ enveLFO | `4291a573` | arpeg, enge, safaz, tuney |
| 🧚 lyte | `fdb2fa15` | - |
| 🐶 middy | `a184f4ae` | arpeg, cntrl, enge, envelfo, lyte, safaz, tuney |
| 🟥 reccy | `2ff5f1aa` | arpeg, baccy, cntrl, dvice, enge, envelfo, lyte, middy, recs, safaz, showco, slyde, streamo, tinkly, tuney, ufor |
| 🎙 recs | `09279796` | showco, streamo |
| 🍃 safaz | `b9ab813a` | - |
| 🎪 showCo | `4b3dfed0` | - |
| 🖼️ slyde | `e67fb76b` | - |
| 🚰 streamO | `fdaed4f0` | showco |
| 🎄 tinkly | `07d28a2a` | lyte |
| 🎶 tuney | `3e678603` | - |
| 🛸 uFor | `1f08d075` | arpeg, baccy, enge, envelfo, lyte, middy, recs, safaz, showco, slyde, streamo, tuney |
