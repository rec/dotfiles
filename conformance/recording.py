"""Run from baccy with the recs environment."""

from pathlib import Path

from baccy.recs import files_being_written
from recs.recording.session_record import (
    AudioFileRecord,
    SessionFooter,
    SessionRecordWriter,
)
from ufor.journal import audio_stream_id, audio_stream_parts


def test_backup_excludes_only_in_progress_files(tmp_path: Path) -> None:
    journal = tmp_path / "session-record.jsonl"
    start = "2026-09-24T20:00:00Z"
    end = "2026-09-24T20:00:01Z"
    writer = SessionRecordWriter(journal, started_at=start)
    stream = audio_stream_id("Mic:1", "L/R", "take:1")
    opened = AudioFileRecord(
        type="file_started",
        timestamp=start,
        stream_id=stream,
        path="take.wav",
        clock_id="mic",
        source_channels=[1],
        sample_rate=48000,
    )
    try:
        writer.write(opened)
        assert audio_stream_parts(stream) == ("Mic:1", "L/R")
        assert set(files_being_written(tmp_path)) == {journal, tmp_path / "take.wav"}
        writer.write(
            opened.model_copy(
                update={
                    "type": "file_finished",
                    "timestamp": end,
                    "quantity_count": 48000,
                }
            )
        )
        assert files_being_written(tmp_path) == [journal]
        writer.write(SessionFooter(ended_at=end, duration_seconds=1))
    finally:
        writer.close()
    assert files_being_written(tmp_path) == []
