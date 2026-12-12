# The unusual suspects: dependency and compatibility report

Regenerate in dotfiles with `uv run --no-sync bin/suspects.py` after
fetching the sibling repositories. Reads local `origin/main` snapshots.
Python scope comes from the manifest. Both lockfiles include transitive
dependencies. A revision match alone does not establish compatibility.

| Consumer | Dependency | Scope | Locked | Current | Revision comparison |
|---|---|---|---|---|---|
| 🧬 arpeg | 〰️ enveLFO | Python envelfo | `c287217a` | `4291a573` | 35 behind |
| 🧬 arpeg | 〰️ enveLFO | Rust | `2ce2778e` | `4291a573` | 31 behind |
| 🧬 arpeg | 🐶 middy | Python midi | `145a4808` | `f329826a` | 10 behind |
| 🧬 arpeg | 🐶 middy | Rust | `145a4808` | `f329826a` | 10 behind |
| 🧬 arpeg | 🟥 reccy | Python dev | `878920ff` | `2ff5f1aa` | 30 behind, 11 ahead |
| 🧬 arpeg | 🛸 uFor | Python runtime | `6491c288` | `71db4e42` | 415 behind, 122 ahead |
| 🧬 arpeg | 🛸 uFor | Rust | `6491c288` | `71db4e42` | 415 behind, 122 ahead |
| 💾 baccy | 🟥 reccy | Python runtime | `../reccy` | `2ff5f1aa` | local path |
| 🤖 cntrl | 🐶 middy | Python emulator | `a78ac236` | `f329826a` | 81 behind, 3 ahead |
| 🤖 cntrl | 🟥 reccy | Python runtime | `a2bbdc5d` | `2ff5f1aa` | 30 behind, 9 ahead |
| 🔌 dvice | 🟥 reccy | Python dev | `a140875b` | `2ff5f1aa` | 20 behind |
| 🚂 enge | 〰️ enveLFO | Python runtime | `1395d15a` | `4291a573` | 8 behind |
| 🚂 enge | 〰️ enveLFO | Rust | `1395d15a` | `4291a573` | 8 behind |
| 🚂 enge | 🐶 middy | Python runtime | `145a4808` | `f329826a` | 10 behind |
| 🚂 enge | 🟥 reccy | Python runtime | `a140875b` | `2ff5f1aa` | 20 behind |
| 🚂 enge | 🛸 uFor | Python runtime | `71db4e42` | `71db4e42` | same |
| 🚂 enge | 🛸 uFor | Rust | `71db4e42` | `71db4e42` | same |
| 〰️ enveLFO | 🐶 middy | Python midi | `de70dfaf` | `f329826a` | 14 behind |
| 〰️ enveLFO | 🐶 middy | Rust | `de70dfaf` | `f329826a` | 14 behind |
| 〰️ enveLFO | 🟥 reccy | Python dev | `b44b6438` | `2ff5f1aa` | history unavailable |
| 〰️ enveLFO | 🛸 uFor | Python runtime | `26a19b62` | `71db4e42` | 415 behind, 358 ahead |
| 🧚 lyte | 🟥 reccy | Python runtime | `a140875b` | `2ff5f1aa` | 20 behind |
| 🧚 lyte | 🎄 tinkly | Python runtime | `73757b37` | `07d28a2a` | 1 behind |
| 🧚 lyte | 🛸 uFor | Python runtime | `3ce4bfd7` | `71db4e42` | 415 behind, 133 ahead |
| 🐶 middy | 🟥 reccy | Python runtime | `ff454477` | `2ff5f1aa` | 19 behind |
| 🐶 middy | 🛸 uFor | Python runtime | `851b9010` | `71db4e42` | 415 behind, 257 ahead |
| 🎙 recs | 🔌 dvice | Python runtime | `d9fabcb9` | `d9fabcb9` | same |
| 🎙 recs | 🟥 reccy | Python runtime | `f6c94ed1` | `2ff5f1aa` | 14 behind |
| 🎙 recs | 🛸 uFor | Python runtime | `3ce4bfd7` | `71db4e42` | 415 behind, 133 ahead |
| 🍃 safaz | 🚂 enge | Python reference | `6224c5b4` | `4bd0f40a` | 31 behind |
| 🍃 safaz | 〰️ enveLFO | Python dev | `1395d15a` | `4291a573` | 8 behind |
| 🍃 safaz | 🐶 middy | Python transitive | `145a4808` | `f329826a` | 10 behind |
| 🍃 safaz | 🟥 reccy | Python runtime | `19aeda30` | `2ff5f1aa` | 12 behind |
| 🍃 safaz | 🛸 uFor | Python runtime | `1762369f` | `71db4e42` | 7 behind |
| 🎪 showCo | 🔌 dvice | Python transitive | `661155cf` | `d9fabcb9` | 3 behind |
| 🎪 showCo | 🟥 reccy | Python runtime | `f6c94ed1` | `2ff5f1aa` | 14 behind |
| 🎪 showCo | 🎙 recs | Python runtime | `c21c2848` | `d6edf862` | 8 behind |
| 🎪 showCo | 🚰 streamO | Python runtime | `675e0c1f` | `fdaed4f0` | 5 behind |
| 🎪 showCo | 🛸 uFor | Python transitive | `b75d80da` | `71db4e42` | 415 behind, 134 ahead |
| 🖼️ slyde | 🟥 reccy | Python runtime | `deeaf9e1` | `2ff5f1aa` | 16 behind |
| 🖼️ slyde | 🛸 uFor | Python runtime | `f4eda4c2` | `71db4e42` | 415 behind, 348 ahead |
| 🚰 streamO | 🔌 dvice | Python transitive | `e2431754` | `d9fabcb9` | 7 behind |
| 🚰 streamO | 🟥 reccy | Python runtime | `a140875b` | `2ff5f1aa` | 20 behind |
| 🚰 streamO | 🎙 recs | Python runtime | `626dfc7e` | `d6edf862` | 31 behind |
| 🚰 streamO | 🛸 uFor | Python transitive | `2d3378a8` | `71db4e42` | 474 behind, 12 ahead |
| 🎄 tinkly | 🟥 reccy | Python dev | `a140875b` | `2ff5f1aa` | 20 behind |
| 🎶 tuney | 🚂 enge | Python runtime | `cb1c4c17` | `4bd0f40a` | 2 behind |
| 🎶 tuney | 〰️ enveLFO | Python transitive | `1395d15a` | `4291a573` | 8 behind |
| 🎶 tuney | 🐶 middy | Python transitive | `145a4808` | `f329826a` | 10 behind |
| 🎶 tuney | 🟥 reccy | Python runtime | `e23e4261` | `2ff5f1aa` | history unavailable |
| 🎶 tuney | 🛸 uFor | Python runtime | `71db4e42` | `71db4e42` | same |
| 🛸 uFor | 🟥 reccy | Python runtime | `a140875b` | `2ff5f1aa` | 20 behind |

## Different revisions within one consumer

- arpeg uses multiple revisions of envelfo.

## Python API changes to check

For direct imports, compare top-level Python definitions
and annotated class fields at the locked and current revisions. A missing
definition or changed field needs review. This scan excludes dynamic
imports, unavailable history, inherited fields and native extensions.
Run consumer tests to
verify behavior.

- `arpeg/tuning.py:9` imports `ufor.arpeggiator.Arpeggiator` (fields changed: bend_range, seed).
- `enge/sampler.py:11` imports `envelfo.callback_envelope.CallbackEnvelopeState` (fields changed: duration, elapsed, entry, target, value).
- `enge/synth.py:13` imports `envelfo.callback_envelope.CallbackEnvelopeState` (fields changed: duration, elapsed, entry, target, value).
- `lyte/authoring.py:27` imports `ufor.preset.PresetScore` (fields changed: parameters).
- `recs/audio/channel_writer.py:17` imports `ufor.time.TickRange` (fields changed: end, start).
- `recs/edit/autocalibrate.py:10` imports `ufor.references.RecordSelector` (fields changed: channel).
- `recs/edit/commands.py:11` imports `ufor.references.RecordSelector` (fields changed: channel).
- `recs/edit/composition.py:9` imports `ufor.time.Rate` (fields changed: denominator, numerator).
- `recs/edit/composition_resources.py:10` imports `ufor.time.Rate` (fields changed: denominator, numerator).
- `recs/edit/generation.py:39` imports `ufor.time.Rate` (fields changed: denominator, numerator).
- `recs/edit/inputs.py:11` imports `ufor.references.RecordSelector` (fields changed: channel).
- `recs/edit/inputs.py:51` imports `ufor.time.Rate` (fields changed: denominator, numerator).
- `recs/edit/materialized.py:286` imports `ufor.time.Rate` (fields changed: denominator, numerator).
- `recs/edit/nested.py:16` imports `ufor.references.RecordSelector` (fields changed: channel).
- `recs/edit/schema.py:16` imports `ufor.references.RecordSelector` (fields changed: channel).
- `recs/edit/track_edit.py:10` imports `ufor.time.Rate` (fields changed: denominator, numerator).
- `recs/midi/writer.py:10` imports `ufor.time.ClockObservation` (fields changed: segment, uncertainty_ticks).
- `recs/midi/writer.py:10` imports `ufor.time.Position` (fields changed: tick).
- `recs/midi/writer.py:10` imports `ufor.time.Rate` (fields changed: denominator, numerator).
- `recs/osc/recorder.py:15` imports `ufor.time.Rate` (fields changed: denominator, numerator).
- `recs/recording/baccy_import.py:21` imports `ufor.time.Rate` (fields changed: denominator, numerator).
- `recs/recording/events.py:8` imports `ufor.time.ClockObservation` (fields changed: segment, uncertainty_ticks).
- `recs/recording/events.py:8` imports `ufor.time.Position` (fields changed: tick).
- `recs/recording/events.py:8` imports `ufor.time.Rate` (fields changed: denominator, numerator).
- `recs/recording/finalize.py:29` imports `ufor.time.Rate` (fields changed: denominator, numerator).
- `recs/recording/legacy_finalize.py:22` imports `ufor.time.Rate` (fields changed: denominator, numerator).
- `recs/recording/legacy_finalize.py:22` imports `ufor.time.TickRange` (fields changed: end, start).
- `recs/recording/recording_session.py:8` imports `ufor.time.ClockObservation` (fields changed: segment, uncertainty_ticks).
- `recs/recording/recording_session.py:8` imports `ufor.time.Position` (fields changed: tick).
- `recs/recording/recording_session.py:8` imports `ufor.time.Rate` (fields changed: denominator, numerator).
- `recs/recording/session_record.py:12` imports `ufor.time.ClockObservation` (fields changed: segment, uncertainty_ticks).
- `safaz/compiler.py:31` imports `ufor.samples.instrument.SampleInstrument` (fields changed: maximum_grains).
- `safaz/compiler.py:31` imports `ufor.samples.instrument.SampleSlot` (fields changed: preserve_attack_frames, stretch_beats).
- `safaz/compiler.py:41` imports `ufor.samples.onset.OnsetGrid` (fields changed: offset_beats, period_beats).
- `safaz/effect_buses.py:8` imports `ufor.samples.instrument.SampleSlot` (fields changed: preserve_attack_frames, stretch_beats).
- `safaz/exporter.py:23` imports `ufor.samples.onset.OnsetGrid` (fields changed: offset_beats, period_beats).

## Snapshot and affected consumers

| Project | Revision | Present in these lockfiles |
|---|---|---|
| 🧬 arpeg | `231e82ac` | - |
| 💾 baccy | `8b780ffc` | - |
| 🤖 cntrl | `4f9a0d13` | - |
| 🔌 dvice | `d9fabcb9` | recs, showco, streamo |
| 🚂 enge | `4bd0f40a` | safaz, tuney |
| 〰️ enveLFO | `4291a573` | arpeg, enge, safaz, tuney |
| 🧚 lyte | `04790d2c` | - |
| 🐶 middy | `f329826a` | arpeg, cntrl, enge, envelfo, safaz, tuney |
| 🟥 reccy | `2ff5f1aa` | arpeg, baccy, cntrl, dvice, enge, envelfo, lyte, middy, recs, safaz, showco, slyde, streamo, tinkly, tuney, ufor |
| 🎙 recs | `d6edf862` | showco, streamo |
| 🍃 safaz | `b9ab813a` | - |
| 🎪 showCo | `81bd0163` | - |
| 🖼️ slyde | `286911c9` | - |
| 🚰 streamO | `fdaed4f0` | showco |
| 🎄 tinkly | `07d28a2a` | lyte |
| 🎶 tuney | `93173534` | - |
| 🛸 uFor | `71db4e42` | arpeg, enge, envelfo, lyte, middy, recs, safaz, showco, slyde, streamo, tuney |
