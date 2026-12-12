# The unusual suspects: dependency and compatibility report

Regenerate in dotfiles with `uv run --no-sync bin/suspects.py` after
fetching the sibling repositories. Reads local `origin/main` snapshots.
Python scope comes from the manifest. Both lockfiles include transitive
dependencies. A revision match alone does not establish compatibility.

| Consumer | Dependency | Scope | Locked | Current | Revision comparison |
|---|---|---|---|---|---|
| 🧬 arpeg | 〰️ enveLFO | Python envelfo | `c287217a` | `4291a573` | 35 behind |
| 🧬 arpeg | 〰️ enveLFO | Rust engelfo | `2ce2778e` | `4291a573` | 31 behind |
| 🧬 arpeg | 🐶 middy | Python midi | `a184f4ae` | `cc496787` | 2 behind |
| 🧬 arpeg | 🐶 middy | Rust middy | `a184f4ae` | `cc496787` | 2 behind |
| 🧬 arpeg | 🐶 middy | Rust middy-pitch | `a184f4ae` | `cc496787` | 2 behind |
| 🧬 arpeg | 🟥 reccy | Python dev | `7aef624a` | `7aef624a` | same |
| 🧬 arpeg | 🛸 uFor | Python runtime | `1f08d075` | `212bc190` | 10 behind |
| 🧬 arpeg | 🛸 uFor | Rust ufor | `6491c288` | `212bc190` | 427 behind, 122 ahead |
| 💾 baccy | 🟥 reccy | Python runtime | `../reccy` | `7aef624a` | local 7aef624a, clean |
| 💾 baccy | 🛸 uFor | Python runtime | `ca485853` | `212bc190` | 3 behind |
| 🤖 cntrl | 🐶 middy | Python emulator | `a78ac236` | `cc496787` | 84 behind, 3 ahead |
| 🤖 cntrl | 🟥 reccy | Python runtime | `7aef624a` | `7aef624a` | same |
| 🔌 dvice | 🟥 reccy | Python dev | `a140875b` | `7aef624a` | 25 behind |
| 🚂 enge | 〰️ enveLFO | Python runtime | `1395d15a` | `4291a573` | 8 behind |
| 🚂 enge | 〰️ enveLFO | Rust engelfo | `1395d15a` | `4291a573` | 8 behind |
| 🚂 enge | 🐶 middy | Python runtime | `145a4808` | `cc496787` | 13 behind |
| 🚂 enge | 🟥 reccy | Python runtime | `7aef624a` | `7aef624a` | same |
| 🚂 enge | 🛸 uFor | Python runtime | `df97aa73` | `212bc190` | 1 behind |
| 🚂 enge | 🛸 uFor | Rust ufor | `fbe9558b` | `212bc190` | 2 behind |
| 〰️ enveLFO | 🐶 middy | Python midi | `de70dfaf` | `cc496787` | 17 behind |
| 〰️ enveLFO | 🐶 middy | Rust middy | `de70dfaf` | `cc496787` | 17 behind |
| 〰️ enveLFO | 🟥 reccy | Python dev | `b44b6438` | `7aef624a` | history unavailable |
| 〰️ enveLFO | 🛸 uFor | Python runtime | `26a19b62` | `212bc190` | 427 behind, 358 ahead |
| 🧚 lyte | 🐶 middy | Python runtime | `a184f4ae` | `cc496787` | 2 behind |
| 🧚 lyte | 🟥 reccy | Python runtime | `7aef624a` | `7aef624a` | same |
| 🧚 lyte | 🎄 tinkly | Python runtime | `73757b37` | `07d28a2a` | 1 behind |
| 🧚 lyte | 🛸 uFor | Python runtime | `ca485853` | `212bc190` | 3 behind |
| 🐶 middy | 🟥 reccy | Python runtime | `7aef624a` | `7aef624a` | same |
| 🐶 middy | 🛸 uFor | Python runtime | `851b9010` | `212bc190` | 427 behind, 257 ahead |
| 🎙 recs | 🔌 dvice | Python runtime | `99ab772c` | `99ab772c` | same |
| 🎙 recs | 🟥 reccy | Python runtime | `4e5bf711` | `7aef624a` | 1 behind |
| 🎙 recs | 🛸 uFor | Python runtime | `ca485853` | `212bc190` | 3 behind |
| 🍃 safaz | 🚂 enge | Python reference | `6224c5b4` | `349d67c6` | 55 behind |
| 🍃 safaz | 〰️ enveLFO | Python dev | `1395d15a` | `4291a573` | 8 behind |
| 🍃 safaz | 🐶 middy | Python transitive | `145a4808` | `cc496787` | 13 behind |
| 🍃 safaz | 🟥 reccy | Python runtime | `7aef624a` | `7aef624a` | same |
| 🍃 safaz | 🛸 uFor | Python runtime | `1762369f` | `212bc190` | 19 behind |
| 🎪 showCo | 🔌 dvice | Python transitive | `99ab772c` | `99ab772c` | same |
| 🎪 showCo | 🟥 reccy | Python runtime | `7aef624a` | `7aef624a` | same |
| 🎪 showCo | 🎙 recs | Python runtime | `ccd1ba12` | `ccd1ba12` | same |
| 🎪 showCo | 🚰 streamO | Python runtime | `6ce652aa` | `6ce652aa` | same |
| 🎪 showCo | 🛸 uFor | Python runtime | `fbe9558b` | `212bc190` | 2 behind |
| 🖼️ slyde | 🟥 reccy | Python runtime | `4e5bf711` | `7aef624a` | 1 behind |
| 🖼️ slyde | 🛸 uFor | Python runtime | `ca485853` | `212bc190` | 3 behind |
| 🚰 streamO | 🔌 dvice | Python transitive | `99ab772c` | `99ab772c` | same |
| 🚰 streamO | 🟥 reccy | Python runtime | `4e5bf711` | `7aef624a` | 1 behind |
| 🚰 streamO | 🎙 recs | Python runtime | `ccd1ba12` | `ccd1ba12` | same |
| 🚰 streamO | 🛸 uFor | Python transitive | `015f6ca3` | `212bc190` | 7 behind |
| 🎄 tinkly | 🟥 reccy | Python dev | `a140875b` | `7aef624a` | 25 behind |
| 🎶 tuney | 🚂 enge | Python runtime | `cb1c4c17` | `349d67c6` | 26 behind |
| 🎶 tuney | 〰️ enveLFO | Python transitive | `1395d15a` | `4291a573` | 8 behind |
| 🎶 tuney | 🐶 middy | Python runtime | `145a4808` | `cc496787` | 13 behind |
| 🎶 tuney | 🟥 reccy | Python runtime | `7aef624a` | `7aef624a` | same |
| 🎶 tuney | 🛸 uFor | Python runtime | `71db4e42` | `212bc190` | 12 behind |
| 🛸 uFor | 🟥 reccy | Python runtime | `4e5bf711` | `7aef624a` | 1 behind |

## Different revisions within one consumer

- arpeg uses multiple revisions of envelfo.
- arpeg uses multiple revisions of ufor.
- enge uses multiple revisions of ufor.

## Python API changes to check

For direct imports, compare top-level Python definitions
and annotated class fields at the locked and current revisions. A missing
definition or changed field needs review. This scan excludes dynamic
imports, unavailable history, inherited fields and native extensions.
New names may be absent from older releases. Check unresolved
re-exports by importing the consumer in the target environment.

- `enge/sampler.py:11` imports `envelfo.callback_envelope.CallbackEnvelopeState` (fields changed: duration, elapsed, entry, target, value).
- `enge/synth.py:14` imports `envelfo.callback_envelope.CallbackEnvelopeState` (fields changed: duration, elapsed, entry, target, value).
- `recs/edit/cli.py:9` imports `ufor.interface.MixBinding` (fields changed: route, tap).
- `recs/edit/composition.py:7` imports `ufor.arrangement.Arrangement` (fields changed: cues, master).
- `recs/edit/generation.py:17` imports `ufor.automation.Automation` (fields changed: target).
- `recs/edit/generation.py:28` imports `ufor.interface.ControlType` (fields changed: quantity).
- `recs/edit/generation.py:28` imports `ufor.interface.MixBinding` (fields changed: route, tap).
- `recs/edit/generation.py:8` imports `ufor.arrangement.Arrangement` (fields changed: cues, master).
- `recs/edit/generation.py:8` imports `ufor.arrangement.BusRoute` (fields changed: name).
- `recs/edit/generation.py:8` imports `ufor.arrangement.Bus` (fields changed: is_return, name, stream).
- `recs/edit/generation.py:8` imports `ufor.arrangement.Track` (fields changed: effects, pan).
- `recs/edit/graph.py:6` imports `ufor.interface.MixBinding` (fields changed: route, tap).
- `recs/edit/render.py:8` imports `ufor.interface.MixBinding` (fields changed: route, tap).
- `recs/edit/resources.py:9` imports `ufor.interface.MixBinding` (fields changed: route, tap).
- `safaz/compiler.py:31` imports `ufor.samples.instrument.SampleInstrument` (fields changed: maximum_grains).
- `safaz/compiler.py:31` imports `ufor.samples.instrument.SampleSlot` (fields changed: preserve_attack_frames, stretch_beats).
- `safaz/compiler.py:41` imports `ufor.samples.onset.OnsetGrid` (fields changed: offset_beats, period_beats).
- `safaz/effect_buses.py:8` imports `ufor.samples.instrument.SampleSlot` (fields changed: preserve_attack_frames, stretch_beats).
- `safaz/exporter.py:23` imports `ufor.samples.onset.OnsetGrid` (fields changed: offset_beats, period_beats).
- `tuney/audio/mixer.py:6` imports `enge.synth.VoiceRenderer` (fields changed: definition, patch_key, patch_state).
- `tuney/audio/voice.py:6` imports `enge.synth.PreparedVoice` (fields changed: oscillator).

## Snapshot and affected consumers

| Project | Revision | Present in these lockfiles |
|---|---|---|
| 🧬 arpeg | `e4eb777a` | - |
| 💾 baccy | `44907d71` | - |
| 🤖 cntrl | `72d2da03` | - |
| 🔌 dvice | `99ab772c` | recs, showco, streamo |
| 🚂 enge | `349d67c6` | safaz, tuney |
| 〰️ enveLFO | `4291a573` | arpeg, enge, safaz, tuney |
| 🧚 lyte | `89b9ebfd` | - |
| 🐶 middy | `cc496787` | arpeg, cntrl, enge, envelfo, lyte, safaz, tuney |
| nmr | `e26cb1a4` | - |
| 🟥 reccy | `7aef624a` | arpeg, baccy, cntrl, dvice, enge, envelfo, lyte, middy, recs, safaz, showco, slyde, streamo, tinkly, tuney, ufor |
| 🎙 recs | `ccd1ba12` | showco, streamo |
| 🍃 safaz | `aa3b9c2f` | - |
| 🎪 showCo | `c4336766` | - |
| 🖼️ slyde | `d26c89f3` | - |
| 🚰 streamO | `6ce652aa` | showco |
| 🎄 tinkly | `07d28a2a` | lyte |
| 🎶 tuney | `7ff601c3` | - |
| 🛸 uFor | `212bc190` | arpeg, baccy, enge, envelfo, lyte, middy, recs, safaz, showco, slyde, streamo, tuney |
