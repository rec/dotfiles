# Can we preserve a whole performance?

**Yes for an offline archive, conditionally for replay.** A show with a sealed
recording, materialized scores and local media can travel as a directory.
A live input, private stream or improvisation cannot be recreated from its
configuration alone. Preserve the observed output and identify every part
that still depends on external state.

This is a feasibility study. No application currently promises to import this
directory as a unit.

## What already travels

| Material | Existing evidence | Remaining work |
|---|---|---|
| Scores and dependencies | [uFor library loader](https://github.com/rec/ufor/blob/71db4e42/ufor/library_files.py) and [asset locations](https://github.com/rec/ufor/blob/71db4e42/ufor/assets.py) | Resolve score references recursively and record the selected versions. Materialize each permitted dependency. |
| Audio, MIDI, OSC and keyboard input | [recs finalization](https://github.com/rec/recs/blob/c877200c/recs/recording/finalize.py) and [chain reader](https://github.com/rec/recs/blob/c877200c/recs/recording/read.py) | Include every continued session, journal, referenced file, gap, clock segment and unfinished-file diagnostic. |
| Instruments and effects | [Controller example](../conformance/controller.py) and [effect matrix](suspects-capabilities.md#audio-processors) | Keep original SFZ, includes and samples alongside imported scores. Record unsupported opcodes, engine revision, backend, sample rate and seeds. |
| Lighting | [Lighting example](../conformance/lighting.py) | Keep animation, layout, LED order, control input and installation mapping. A submitted packet cannot establish what appeared on the LEDs. |
| Slides | [slyde run report](https://github.com/rec/slyde/blob/bb1f2e5/slyde/run_report.py) | Freeze the resolved image list, audio, captions and manual choices. Preserve both logical playback and elapsed observations, including dropped counts. |
| Broadcast | [uFor aired events](https://github.com/rec/ufor/blob/71db4e42/ufor/broadcast.py) | Include actual encoder output when available. Distinguish submitted, delivered, substituted and failed sections. Never infer delivery from the planned programme. |
| Coordination | [showCo incidents](https://github.com/rec/showco/blob/fc2639c/showco/runtime/incidents.py) | Its retained history is capped at 100 incidents. Earlier transitions may already be lost. Mark the available interval. |
| Backup | [baccy journal handling](https://github.com/rec/baccy/blob/45e6856/baccy/recs.py) | Verify restored bytes against the original inventory. A successful upload of selected tracks does not establish coverage of scores, slides or reports. |

## Smallest useful package

Keep the native session directory intact. Recs validates journal-relative
paths, so flattening files or renaming duplicate basenames breaks recovery.
One possible layout for an illustrative two-part show follows.

```text
show/
  inventory.json
  scores/                 original scores and their resolved library entries
  assets/                 samples, slide images, captions, lighting layout
  capture/part-1/         recording.toml, session-record.jsonl, media
  capture/part-2/         continuation with its own index, journal and media
  observations/           slide run, incidents, aired events and clock evidence
  renders/                captured output and optional offline reference mix
```

The proposed inventory should locate each entry point, identify the originating
run, associate original paths with packaged paths, and record byte lengths and
SHA-256 digests for every payload. Exclude the inventory itself from that list.
Keep the original score unchanged if a relocated copy is needed for playback.
Record the relationship between the two. A slyde score-model digest covers
serialized model data. It cannot verify the original TOML bytes or referenced images.

For each uFor asset, inspect the location and measured content separately.
A content object can omit both measurements. Compute missing values from
the copied bytes and compare any declared values. Resolve volume, Git and
download references before calling a package self-contained. For a live
stream or Python provider, retain its captured output or mark it unavailable.
Do not execute provider code during inventory inspection. Exclude credentials,
ingest keys, private endpoints and machine settings from shared copies.

## How to reconstruct time

Keep native integer ticks, rational rates, source order, run identity and
clock segment. A [clock observation](https://github.com/rec/ufor/blob/71db4e42/ufor/time.py)
pairs two positions and may include uncertainty. Equal nominal rates alone
say nothing about simultaneous starts. Convert relative to a measured anchor
within one segment. Keep unanchored observations on separate timelines.
Do not invent an offset across a reconnect or treat uncertainty as zero.

For example, suppose a measured anchor places slide tick zero at capture
frame 96,000. At 1,000 ticks per second and 48,000 frames per second, pause
at elapsed tick 1,000 maps to frame 144,000. Resume at elapsed tick 6,000
maps to 384,000. Both actions have playback tick 1,000. Mapping by playback
position would lose five seconds. This calculation assumes no intervening
clock reset or drift and illustrates the [slyde conformance case](suspects-conformance.md).

## Decision criteria for a first restore

1. Finalize only closed sessions. Preserve partial evidence separately if a
   writer crashed. Check the original measurements again after copying.
2. Restore to a different root without access to the original library, device
   or network. Resolve every required reference and check each file digest.
3. Reopen both recording segments, preserve their gap and continuation, and
   reproduce the pause and resume example. Remove one sample in a disposable
   test fixture and require an explicit missing-reference diagnostic.
4. Compare a one-second 48 kHz reference render with the restored render
   using the same engine and backend. Keep file integrity, audible equivalence
   and proof of broadcast delivery as separate conclusions.
5. Report which outputs are replayable, which are preserved recordings only,
   and which are missing. A package can be valuable evidence even when a
   complete re-performance is impossible.

**Additional work beyond the prompt**

None. The layout and restore criteria are research findings. No archive
writer, packaging format or host integration was added.
