# Cross-project conformance examples

These examples use real project code with local files, simulated clocks
and in-memory messages. No device, service or cloud account is required.
The [capability report](suspects-capabilities.md) describes source coverage.
These checks exercise particular paths through those capabilities.

## Running the examples

Start each command in the named repository with sibling checkouts and
non-editable environments installed from their lockfiles. For the controller
case, sync enge with its native extension first. The archive cases need
POSIX directory descriptors. On Windows use the environment’s Scripts
directory wherever a command below uses bin.

The explicit file names keep optional host dependencies out of dotfiles’
own pytest discovery. Use the indicated interpreter so the installed
consumer libraries and native extensions come from one environment.

| Start in | Command |
|---|---|
| cntrl | `uv run --project ../enge --no-sync --with soundfile --with simpleeval --with mido python -m pytest -q -o "pythonpath=../safaz ../baccy" ../dotfiles/conformance/controller.py` |
| tuney | `.venv/bin/python -m pytest -q --rootdir=../dotfiles -o "pythonpath=../tuney ../arpeg" ../dotfiles/conformance/tuning.py` |
| baccy | `uv run --project ../recs --frozen --no-editable --with simpleeval python -m pytest -q -o "pythonpath=../recs" ../dotfiles/conformance/recording.py` |
| lyte | `uv run --frozen --no-editable --with sounddevice --with threa python -m pytest -q --rootdir=../dotfiles -o "pythonpath=../showco ../recs ../dvice" ../dotfiles/conformance/lighting.py` |
| arpeg | `.venv/bin/python -m pytest -q test/test_envelfo.py::test_composition_trace_and_restoration` |
| baccy | `.venv/bin/python -m pytest -q test/test_upload.py::test_upload_accepts_headerless_compact_audio_records` |
| showco | `.venv/bin/python -m pytest -q test/test_lyte.py::LyteClientTests::test_test_returns_queued_result` |
| slyde | `.venv/bin/python -m pytest -q test/test_run_report.py::test_run_report_keeps_elapsed_time_and_playback_time_separate` |
| streamo | `.venv/bin/python -m pytest -q test/test_recs_input.py::test_recs_pcm_uses_existing_mute_gain_and_metering` |
| showco | `.venv/bin/python -m pytest -q ../dotfiles/conformance/releases.py` |
| dotfiles | `uv run --project ../showco --frozen --no-editable --with simpleeval python -m pytest -q -p conformance.conftest -o "pythonpath=../slyde ../baccy ../recs ../showco" bin/timeline_example.py` |

## What to check

1. **SFZ import and render.** [Controller and instrument](../conformance/controller.py)
   gives safaz a one-region SFZ and a WAV. Enge prepares the resulting uFor
   instrument. A one-second, 48 kHz WAV must contain a 440 Hz tone and a silent tail.
   An unknown opcode allows audition with a warning. The archive retains
   the unsupported features, the render and enge's peak and loudness report.
2. **Scala tuning.** [Tuning](../conformance/tuning.py) uses the same Scala file
   for tuney and arpeg. After the 660 Hz key survives a byte-for-byte middy
   dump round trip, transposition takes it above the register. Check rejection
   and folding by both 2/1 and 5/2, including the encoded residual pitch.
3. **Modulated arpeggio.** Arpeg’s [composition trace](https://github.com/rec/arpeg/blob/231e82a/conformance/envelfo-composition.toml)
   checks enveLFO values, restored state and middy output bytes with and
   without intermediate polling.
4. **Preserving a capture.** [Recording](../conformance/recording.py) feeds a
   real recs journal to baccy after each write. An escaped track name must
   survive, the take must become eligible at finish, and the journal must
   remain protected until the footer. The restore cases also compare both
   takes and journals byte for byte after moving the archive and hiding
   the source. Version 3 is complete. A torn footer or unsupported version
   is incomplete. The command adds baccy's simpleeval dependency for the
   archive reader. The baccy dry run separately checks
   legacy upload selection for two clock configurations. No transfer occurs.
5. **Streaming a capture.** The streamO example feeds 960-frame blocks through
   the recs input path and compares 48,000 stereo frames with the expected
   gain, mute and metering results. It stops before the network encoder.
6. **Lighting.** [The light test](../conformance/lighting.py) passes showCo's
   request to lyte in memory. It checks the echoed 30 percent level and
   one-second duration, renders 301 LEDs and verifies tinkly's 900 and
   3 byte payloads. Blackout, no pixel outputs and an incomplete reply
   must all fail. No network connection or physical output is involved.
7. **Slideshow timing.** Slyde reads its uFor probe and records a five-second
   pause. Elapsed time advances from 1,000 to 6,000 ticks while the playhead
   remains at 1,000.
8. **Controller input.** The controller example passes note-on and note-off
   through cntrl’s host packet handling, middy’s decoder and enge’s MIDI
   converter. Two overlapping notes share a key. The first release stops
   the older voice. The second leaves silence. A gain effect driven by
   enveLFO must give the same samples across a split around the first release.
9. **Release order.** [The planner test](../conformance/releases.py) checks
   the 17 selected manifests against the order showCo would use. It verifies
   that slyde is excluded and publishes nothing.
10. **Restored timeline.** [The archive test](../bin/timeline_example.py) reads
    recs, slyde and showCo contributions after moving the archive and hiding
    the originals. Incidents during pauses, gaps and drops remain visible.
    Without a clock anchor, slide observations keep their own order.

## Recording the result

The tests in `conformance/` print the revisions of loaded suspects.
The timeline command loads the same pytest plugin explicitly. A local
wheel may lack a Git revision. Record the build revision separately in
that case. Never infer it from the current branch of a nearby checkout.

The [checked examples](suspects-capabilities.md#checked-examples) record
the musical runs. The installed enge Python sources matched `eb72a28`.
For the native extension the install metadata identifies version 0.2.0
without a commit. Keep these records separate from the
[dependency report](suspects-dependencies.md), which reads Git and locks.
Update the examples in `bin/suspects_capabilities.py` after a successful
rerun, then regenerate the reports.
