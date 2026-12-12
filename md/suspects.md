# The unusual suspects

Start with the [conformance examples](suspects-conformance.md) to check a
handoff between projects. For a live-show investigation, use the
[timeline](suspects-timeline.md).

| Question | Report |
|---|---|
| Which revisions are the hosts using? | [Dependencies and compatibility](suspects-dependencies.md) |
| Where are scores, audio processors and light effects handled? | [Capability tables](suspects-capabilities.md) |
| Can one project consume another project's output? | [Eight conformance examples](suspects-conformance.md) |
| What happened during a performance? | [Timeline instructions and example](suspects-timeline.md) |
| Can a performance be archived and replayed? | [Performance package study](suspects-performance-package.md) |

## Refreshing the reports

After fetching the sibling repositories, run `uv run --no-sync bin/suspects.py`
from dotfiles. It reads local origin/main revisions without changing branches
or installing host applications. The dependency and capability tables
are generated together. The conformance examples use installed environments
and have separate commands. A source reference alone does not demonstrate
compatibility.

## Integration decisions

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

## Implementation commits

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
