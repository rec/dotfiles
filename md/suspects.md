# The unusual suspects

Start with the [conformance examples](suspects-conformance.md) to check a
handoff between projects. For a live-show investigation, use the
[timeline](suspects-timeline.md).

| Question | Report |
|---|---|
| Which revisions are the hosts using? | [Dependencies and compatibility](suspects-dependencies.md) |
| Where are scores, audio processors and light effects handled? | [Capability tables](suspects-capabilities.md) |
| Can one project consume another project's output? | [Conformance examples](suspects-conformance.md) |
| What happened during a performance? | [Timeline instructions and example](suspects-timeline.md) |
| Can a performance be archived and replayed? | [Performance package study](suspects-performance-package.md) |

## Refreshing the reports

After fetching the sibling repositories, run `uv run --no-sync bin/suspects.py`
from dotfiles. It reads local origin/main revisions without changing branches
or installing host applications. The dependency and capability tables
are generated together. The conformance examples use installed environments
and have separate commands. A source reference alone does not demonstrate
compatibility.

## Second review

The [second review](https://github.com/rec/test/blob/9139ead/md/cross-project.md)
asked what a successful result promises when another project uses it.

- An unsupported journal leaves a verifiable copy of the raw evidence.
  baccy reports incomplete coverage with exit 3. Changed bytes still fail.
- recs, slyde and showCo write [archive contributions](https://github.com/rec/baccy/blob/44907d71/doc/archive.md).
  The timeline checks the restored material and keeps unanchored events
  in local order. The meaning of an nmr name after repacking remains open.
- showCo reports capture separately from service readiness and write
  progress. A fresh alternate can cover a mixer. Failed discovery with
  no fresh evidence leaves capture unknown.
- The [lighting example](../conformance/lighting.py) checks the request,
  reply and packet sizes in memory. The [musical checks](suspects-capabilities.md#checked-examples)
  cover tuning boundaries, note lifetimes, import warnings and effect state.

### Verification on 12 December 2026

The [conformance commands](suspects-conformance.md) passed 23 cases,
including the release order for 18 projects. The examples used sibling
sources and installed packages. The release plan was checked offline.
No release tags or packages were published.

These imports passed on macOS with Python 3.13 in three configurations.
The first used non-editable locked environments. The other two used
isolated wheels with the prepared provider versions and then main.
These checks cover the dependencies changed here. They do not establish
minimum versions for every third-party library or optional feature.

| Consumer | Modules checked |
|---|---|
| showco | `showco.runtime.twitch`, `showco.deployment.releases`, `showco.runtime.recording_progress` |
| streamo | `streamo.preflight`, `streamo.recs_input` |
| slyde | `slyde.probe` |
| lyte | `lyte.installation`, `lyte.output_diagnostics` |
| recs | `recs.daemon.preflight`, `recs.runtime.readiness` |
| baccy | `baccy.destination_checks`, `baccy.performance` |
| ufor | `ufor.library` |
| arpeg | `arpeg.expression` |

Build each wheel with `uv build --wheel`. From outside the consumer,
use `uv run --project ../showco --frozen --no-editable python -I -m pydoc showco.runtime.twitch`
for the locked check. For the isolated check, start in the directory
containing the built wheels and run
`uv run --isolated --no-project --python 3.13 --with ./showco-0.3.0-py3-none-any.whl`
followed by one `--with` per provider wheel and
`python -I -m pydoc showco.runtime.twitch`.
Check the module path in the output.

For showCo the provider builds were reccy 0.2.2, dvice 0.2.1, recs 0.13.2,
streamO 0.2.1 and uFor 0.3.1. The uFor builds used `ca485853` and
`212bc190`. Other providers shared a revision between those runs.
The lyte and arpeg checks also used middy 0.3.1. Without the new dvice
and middy wheels, imports failed on `input_device_index` and
`normalize_pitch_bend` respectively.

### Second review commits

| Project | Commit | Message |
|---|---|---|
| reccy | [`740c94ee`](https://github.com/rec/reccy/commit/740c94ee8e0dd63eee08e3542ab5341909d92365) | Keep missing required checks in Report.failures after list mutation |
| reccy | [`4e5bf711`](https://github.com/rec/reccy/commit/4e5bf7117c5014c84d0f594bec2e97dbd3cd534d) | Prepare reccy 0.2.2 with shared checks |
| reccy | [`7aef624a`](https://github.com/rec/reccy/commit/7aef624ab633d3086e42a1a998a4808eea06a61d) | Package the shared lyte service identity in reccy/services |
| ufor | [`98b5c1c0`](https://github.com/rec/ufor/commit/98b5c1c0179a6ae7cfa25c0238827ab20f2dde61) | Distinguish supported recording journals before interpreting stored counts |
| ufor | [`ca485853`](https://github.com/rec/ufor/commit/ca48585346779ab33a3548a8ba04db6f16745a4f) | Prepare uFor 0.3.1 with journal classification and require reccy 0.2.2 |
| baccy | [`2b735677`](https://github.com/rec/baccy/commit/2b735677248e73c41d849a2329f6e642674f2e97) | Require uFor 0.3.1 and reccy 0.2.2 for archives and checks |
| baccy | [`890aa66c`](https://github.com/rec/baccy/commit/890aa66cf7c5db53b0378f082310e5640bbabf29) | Preserve unsupported journals as incomplete archive evidence |
| baccy | [`44907d71`](https://github.com/rec/baccy/commit/44907d718f38482d05737312159143af3260f81c) | Document automatic host contributions in doc/archive.md |
| streamo | [`797cb5a2`](https://github.com/rec/streamo/commit/797cb5a2633f67ff524dfd1f55e0e3df82c4f32f) | Prepare streamO 0.2.1 with forwarding checks and require reccy 0.2.2 |
| streamo | [`6ce652aa`](https://github.com/rec/streamo/commit/6ce652aa8c1036efd169287b0d1138ebb55cdbbc) | Require recs 0.13.2 for audio stream age limits |
| recs | [`827a018d`](https://github.com/rec/recs/commit/827a018d475cb6ffeae10644064d3fc0b09258a2) | Require reccy 0.2.2 and uFor 0.3.1 for recording checks |
| recs | [`75cb528c`](https://github.com/rec/recs/commit/75cb528c9f2a4616aab7c63bcf6417ad97b6a0d4) | Report configured audio inputs and discovery completeness in StatusSnapshot |
| recs | [`f5185641`](https://github.com/rec/recs/commit/f5185641eb0494122daf4be6ec9f3cc8be018120) | Prepare recs 0.13.2 with input discovery evidence |
| recs | [`afc885cc`](https://github.com/rec/recs/commit/afc885cce5c211835626f8adb017e68c0d00d44e) | Write a baccy contribution when finalizing the first session in a chain |
| recs | [`ccd1ba12`](https://github.com/rec/recs/commit/ccd1ba12eb731346c85aab1782d57bb45154adfd) | Require dvice 0.2.1 for input device index resolution |
| lyte | [`e7521a53`](https://github.com/rec/lyte/commit/e7521a53f5e567ba805036f4865655cfb34de93f) | Require reccy 0.2.2 and uFor 0.3.1 for playback checks |
| lyte | [`dc7515d8`](https://github.com/rec/lyte/commit/dc7515d88aba1b2ee68d7ef512b23923dcf9e245) | Pin reccy with the shared lyte service descriptor |
| lyte | [`45398534`](https://github.com/rec/lyte/commit/4539853420fd542735ed676230526b52163a985a) | Use the shared reccy service descriptor in installation.py |
| lyte | [`4d2adf8a`](https://github.com/rec/lyte/commit/4d2adf8af29b2d7f75e5e42fcd347b8e4352b018) | Generate doc/service.md from installation command examples |
| lyte | [`89b9ebfd`](https://github.com/rec/lyte/commit/89b9ebfdb2cd500ece48f4764e0cb352aa1af000) | Require middy 0.3.1 for normalized pitch bend input |
| slyde | [`483351b5`](https://github.com/rec/slyde/commit/483351b530e70f9123a9967684da4f56f2992c94) | Require reccy 0.2.2 and uFor 0.3.1 for playback checks |
| slyde | [`d26c89f3`](https://github.com/rec/slyde/commit/d26c89f3aee339cc9bba0aca752276ed14954134) | Save measured score and playback contributions beside completed run reports |
| showco | [`b4e6422c`](https://github.com/rec/showco/commit/b4e6422c11f712383aaa3cf664bf6fb8e96dd70f) | Require streamO 0.2.1, reccy 0.2.2 and uFor 0.3.1 for show checks |
| showco | [`b77a22d9`](https://github.com/rec/showco/commit/b77a22d9eb73a194d55f3599aac75424a05d17de) | Require recs 0.13.2 and pin the shared lyte service descriptor |
| showco | [`38ff7d77`](https://github.com/rec/showco/commit/38ff7d77c2a1d3d9ffb582248599df5579cad252) | Resolve installed service descriptors and verify lyte test replies |
| showco | [`71314e28`](https://github.com/rec/showco/commit/71314e2833534a8fc7baa44642bf9ca558220a89) | Report capture readiness for required mixers and inputs from one snapshot |
| showco | [`ec7599d3`](https://github.com/rec/showco/commit/ec7599d3fc3db53c51dacf3fa5106e52707d4bb6) | Save an archive contribution and incident snapshot for each showCo run |
| showco | [`c4336766`](https://github.com/rec/showco/commit/c43367668e4815e346c2aabcaf430c39ecef9089) | Lock recs and streamO with dvice 0.2.1 |
| dotfiles | [`5ca43159`](https://github.com/rec/dotfiles/commit/5ca43159a92139bb612a136860871fecebb99b70) | Verify restored recs continuations against original takes in conformance/recording.py |
| dotfiles | [`19eb9730`](https://github.com/rec/dotfiles/commit/19eb9730b55392c9646dde4744209c9117b84afd) | Detect newly required imports and local checkout drift in suspects.py |
| dotfiles | [`9af5643b`](https://github.com/rec/dotfiles/commit/9af5643bd3b56f0916a5ba92befa208130bd21f1) | Exercise showCo, lyte and tinkly together in conformance/lighting.py |
| dotfiles | [`593d71f2`](https://github.com/rec/dotfiles/commit/593d71f2fe4d98b3ccdca25d7a7e8fe61f72bc1c) | Reconstruct verified performance archives in suspects_timeline.py |
| arpeg | [`e4eb777a`](https://github.com/rec/arpeg/commit/e4eb777a9d6d2841f05d80fccd63851d405be3dc) | Require middy 0.3.1 for MIDI expression conversion |
| dvice | [`99ab772c`](https://github.com/rec/dvice/commit/99ab772cf00b6eb528dca4b63fce6dedcbc54aab) | Prepare dvice 0.2.1 with input device index resolution |
| dotfiles | [`00f75cb5`](https://github.com/rec/dotfiles/commit/00f75cb5db9faffd1785b97a86aee38fdee334e0) | Check realized tuning and archived audio in conformance examples and refresh reports |

### Release planner and related dependency updates

| Project | Commit | Message |
|---|---|---|
| showco | [`f83d14ba`](https://github.com/rec/showco/commit/f83d14baba13ef6c3293d80fc61ac779d946cb4d) | Extend the showCo release planner to all 18 suspects |
| showco | [`ec926495`](https://github.com/rec/showco/commit/ec92649502e710ab2f7504e537e0651eb6debc06) | fixup! Extend the showCo release planner to all 18 suspects |
| dotfiles | [`835dada7`](https://github.com/rec/dotfiles/commit/835dada77b617bb354e96b61a5b05e776796ae77) | Check showCo release order against all 18 manifests in conformance/releases.py |
| enge | [`eb72a283`](https://github.com/rec/enge/commit/eb72a283c1cfae3d809b90c34235c5c6dbc6ed82) | Require reccy 0.2.2 for effect preparation checks |
| safaz | [`aa3b9c2f`](https://github.com/rec/safaz/commit/aa3b9c2fd5886697397fb4cdb620065d98364685) | Require reccy 0.2.2 for SFZ readiness checks |
| cntrl | [`72d2da03`](https://github.com/rec/cntrl/commit/72d2da033639c9eeae88ae4c3e5dd8022ff507d3) | Require reccy 0.2.2 for deployment space checks in backups.py |
| middy | [`cc496787`](https://github.com/rec/middy/commit/cc496787fa7c2d3b7dce0e5decaf232ef6a43dba) | Require reccy 0.2.2 for monitor checks in _monitor.py |
| arpeg | [`c7b94fe0`](https://github.com/rec/arpeg/commit/c7b94fe06590be849e9e0764bbeac310658d9bf4) | Require reccy 0.2.2 for development performance checks |
| tuney | [`7ff601c3`](https://github.com/rec/tuney/commit/7ff601c380a184b083a27a61b0b197e5c4d4b341) | Require reccy 0.2.2 for playback diagnostics |

## First review

### Integration decisions

- Tuney and middy agree on the full tuning dump checksum. Equal temperament
  with the padded Tuney name gives `0x7B`. Middy's existing decoder continues
  to accept its legacy inputs.
- Dvice resolves the selected input by identity in the recording process.
  Device indices can change between selection and opening. A missing or
  ambiguous match stops the open.
- Reccy owns common service infrastructure and atomic publication. The
  controller's exclusive creation and Tuney's cancellable export retain
  their distinct lifetimes.
- uFor owns journal identities, file pairing, stored counts and observation
  ordering. Recs owns finalization and baccy owns backup policy. Imported
  zero-to-zero placeholders remain eligible for baccy's offline repair.
- Middy supplies signed pitch conversion to lyte and arpeg. The Rust math
  crate has no device dependencies. Arpeg's MIDI lane conversion retains
  exact fractions and rounds halfway values upward.

### Implementation commits

The links identify the changes behind these reports, grouped by repository.
The report refresh itself is recorded in this file's history.

| Project | Commit | Message |
|---|---|---|
| tuney | [`1e75ace`](https://github.com/rec/tuney/commit/1e75ace5206b3cbb4c07791ea0529109f27a30ac) | Align tuning_dump.py checksums with middy |
| tuney | [`9317353`](https://github.com/rec/tuney/commit/931735341c5a22ce6b44b491e23749b50f91a77a) | Update tuney for uFor 0.3 tuning tables and scale selection |
| tuney | [`3e67860`](https://github.com/rec/tuney/commit/3e6786033f4108890d8d7a1f3d6a4609468e174c) | Use middy for pitch conversion and encoding in tuning_dump.py |
| dvice | [`d9fabcb`](https://github.com/rec/dvice/commit/d9fabcb9f1bbb8577f4507d5ae322618c73322c0) | Resolve input device keys to current PortAudio indices in device.py |
| reccy | [`2ff5f1a`](https://github.com/rec/reccy/commit/2ff5f1aae7034dc1834b41568adf1f979d07fa0e) | Remove duplicate device_key from device.py |
| recs | [`c043adeb`](https://github.com/rec/recs/commit/c043adebfb2576dd8bcbb19a33d122b6255b63c7) | Use dvice for audio device identity throughout recs |
| recs | [`d6edf862`](https://github.com/rec/recs/commit/d6edf862d69c6264fb79b1de2f051b7db8ca3ecc) | Open the selected input by its current device index in device.py |
| recs | [`c877200c`](https://github.com/rec/recs/commit/c877200c7a09d8f9a14b4e5a1135398444c64a60) | Use reccy service paths, renderers and controller directly in recs |
| recs | [`1d1a7a0e`](https://github.com/rec/recs/commit/1d1a7a0ee2fe6e4943fe4a87622d2bbd0a3fa105) | Update uv.lock for uFor journal semantics |
| recs | [`09279796`](https://github.com/rec/recs/commit/092797963c5f27862425d5cd85d65f2a97e752fc) | Use uFor file lifecycle and stream identities in recs |
| baccy | [`45e6856`](https://github.com/rec/baccy/commit/45e6856482b55d2f4dbd2952d96bd3876a6728ef) | Use reccy to publish catalog snapshots and encoded uploads atomically |
| baccy | [`1f134d7`](https://github.com/rec/baccy/commit/1f134d761ee48706a691b3ebb867c12de84e3397) | Distinguish stored audio length from journal timeline positions in baccy |
| baccy | [`d01a879`](https://github.com/rec/baccy/commit/d01a8793db7602277f444cea50f5868099cce7a9) | Add uFor journal support to baccy dependencies |
| baccy | [`6a7d555`](https://github.com/rec/baccy/commit/6a7d55587cc989491aad2190d450d13a67c56d0d) | Interpret recording journals with uFor in baccy |
| uFor | [`4e8b262`](https://github.com/rec/ufor/commit/4e8b262919d9332b90e877245c2304c6869bf883) | Share recording journal rules and native performance observations in uFor |
| slyde | [`bb1f2e5`](https://github.com/rec/slyde/commit/bb1f2e5bfc48ff6040f3b0b5cabe59d973b5d71c) | Use reccy for atomic publication in run_report.py |
| slyde | [`7dc43a2`](https://github.com/rec/slyde/commit/7dc43a2ab8bd58f79f1c793f48705ac8bb00c280) | Update uFor for shared playback observations |
| slyde | [`e67fb76`](https://github.com/rec/slyde/commit/e67fb76b4318308e8826368ace1e2468244494d8) | Use uFor playback observations in run_report.py |
| showCo | [`32335fc`](https://github.com/rec/showco/commit/32335fcc558a2a0a56998e9e513a8964aa71daa3) | Declare uFor directly for showCo journal reports |
| showCo | [`4b3dfed`](https://github.com/rec/showco/commit/4b3dfed03b16a8358788ac75d5e74a81c1bb7710) | Use uFor journal stream identities in report_scan.py |
| middy | [`a184f4a`](https://github.com/rec/middy/commit/a184f4aef7daf22b7089f2af9ea84eb40462c7c2) | Share exact MIDI pitch bend conversions across Rust and Python |
| arpeg | [`f8735bc`](https://github.com/rec/arpeg/commit/f8735bcee41d1b32df9d62f3f88c0bfbddedee96) | Update middy and add its device-independent pitch crate to arpeg-midi |
| arpeg | [`4dda703`](https://github.com/rec/arpeg/commit/4dda703b8a93d5f422aad06406c949053d26b4c8) | Use middy pitch conversion in Python and Rust expression lanes |
| lyte | [`507f2c8`](https://github.com/rec/lyte/commit/507f2c802c723a56dec87bf76f6e3ec3d89f1ead) | Add middy pitch conversion support to lyte dependencies |
| lyte | [`fdb2fa1`](https://github.com/rec/lyte/commit/fdb2fa155cd1148468a4590ca52014b6cdcccccc) | Use middy for pitch bend in lyte MIDI and runtime controls |
| dotfiles | [`a690741`](https://github.com/rec/dotfiles/commit/a690741cf208946cc52c09eda7ca9576ef9f564e) | Generate the suspects dependency and compatibility report |
| dotfiles | [`86f4c0e`](https://github.com/rec/dotfiles/commit/86f4c0ea72b4bba28e8ad0d1c11d569c9c173e5d) | Generate score consumer and effect capability reports from source |
| dotfiles | [`3e58ffe`](https://github.com/rec/dotfiles/commit/3e58ffec4906f58a91541e52832c1b5dc619f4b0) | Exercise eight cross-project performance scenarios in conformance examples |
| dotfiles | [`6c92e3c`](https://github.com/rec/dotfiles/commit/6c92e3c5bda80a10001b8fbb2686faebea0d3735) | Investigate portable performance archives and replay requirements |
| dotfiles | [`0c41f2f`](https://github.com/rec/dotfiles/commit/0c41f2f7e7951961f4114ba005b3d84cd958ecba) | Combine recs, showCo, slyde and aired observations in a timeline report |
