"""Run explicitly with the showCo environment and uFor observations."""

import json
from pathlib import Path

import pytest
from pytest_regressions.file_regression import FileRegressionFixture
from suspects_timeline import Timeline, report


def test_elapsed_pause_and_incidents_share_only_measured_time(
    tmp_path: Path, file_regression: FileRegressionFixture
) -> None:
    journal = tmp_path / "session-record.jsonl"
    journal.write_text(
        '{"type":"header","version":5,"started_at":"2026-01-01T10:00:00Z","session_id":"concert"}\n'
    )
    incidents = tmp_path / "incidents.json"
    incidents.write_text(
        json.dumps(
            {
                "incidents": [
                    {
                        "timestamp": "2026-01-01T11:00:04+01:00",
                        "message": "Stream offline",
                    }
                ]
            }
        )
    )
    slides = tmp_path / "slides.json"
    examples = Path(__file__).resolve().parents[2] / "ufor" / "conformance"
    data = json.loads((examples / "observations.json").read_text())
    slides.write_text(
        json.dumps(
            dict(
                format="slyde-run",
                version=1,
                observations=data["observations"],
                timebase=data["timebase"],
                dropped_observations=2,
            )
        )
    )
    timeline = Timeline(
        journals=[journal],
        incidents=incidents,
        slides=slides,
        slides_zero="2026-01-01T10:00:00Z",
        broadcast=examples / "broadcast.json",
    )
    file_regression.check(report(timeline))
    with pytest.raises(ValueError, match="offset"):
        report(timeline.model_copy(update={"slides_zero": "2026-01-01T10:00:00"}))


@pytest.mark.parametrize("anchored", [True, False])
def test_restore_host_contributions_without_originals(
    tmp_path: Path, anchored: bool
) -> None:
    from datetime import UTC, datetime
    from shutil import copytree

    from baccy import archive
    from recs.recording import session_record
    from recs.recording.finalize import finalize_recording
    from showco.runtime.incidents import IncidentHistory, IncidentTimeline
    from showco.runtime.models import Incident
    from slyde.assets import read_show
    from slyde.run_report import RunReport
    from ufor.recording import Gap, GapReason

    source = tmp_path / "source"
    fixtures = Path(__file__).resolve().parents[2] / "slyde/test/fixtures"
    copytree(fixtures, source)
    score = source / "probe.json"
    clock = iter([0, 1_000_000_000, 6_000_000_000, 7_000_000_000])
    run = RunReport(read_show(score), score, clock.__next__, lambda: 0)
    run.record("pause", 1000)
    run.record("resume", 1000)
    run.finish("stopped", 2000, None)
    run.dropped = 2
    run.save(source / "run.json")
    slides = source / "run.json.contribution.json"
    if not anchored:
        value = json.loads(slides.read_bytes())
        segment = value["playback"][0]
        del segment["anchor"], segment["session_timebase"]
        slides.write_text(json.dumps(value))

    history = IncidentTimeline(source / "incidents.json")
    history.write(
        IncidentHistory(
            incidents=[
                Incident(
                    timestamp=datetime.fromtimestamp(4, UTC), message="Stream offline"
                )
            ]
        )
    )
    (incidents,) = source.glob("incidents.*.contribution.json")
    journal = source / "capture/session-record.jsonl"
    writer = session_record.SessionRecordWriter(journal, "1970-01-01T00:00:00Z")
    try:
        writer.write(
            session_record.AudioTimelineRecord(
                stream_id="audio:Mic:Voice",
                clock_id="mic",
                source_channels=[1],
                source="Mic",
                track_name="Voice",
                sample_rate=48000,
                start=0,
                end=48000,
                gaps=[Gap(start=0, end=48000, reason=GapReason.disconnected)],
            )
        )
        writer.write(
            session_record.SessionFooter(
                ended_at="1970-01-01T00:00:01Z",
                duration_seconds=1,
            )
        )
    finally:
        writer.close()
    finalize_recording(journal)

    package = tmp_path / "package"
    inventory = archive.create(
        package, [slides, incidents, source / "capture.contribution.json"]
    )
    assert not inventory.incomplete
    before = report(Timeline(archive=package))
    source.rename(tmp_path / "offline")
    destination = tmp_path / "restored"
    archive.restore(package.rename(tmp_path / "moved"), destination)
    after = report(Timeline(archive=destination))
    assert before == after
    assert "gap [0, 48000) disconnected" in after
    assert "slyde dropped 2 observations" in after
    pause = after.index("pause playback=1000")
    resume = after.index("resume playback=1000")
    incident = after.index("Stream offline")
    if anchored:
        assert pause < incident < resume
    else:
        assert incident < after.index("Native positions") < pause < resume
    (destination / "1/run.json").write_text("{}")
    with pytest.raises(ValueError, match="content mismatch"):
        report(Timeline(archive=destination))
