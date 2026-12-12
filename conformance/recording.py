"""Run from baccy with the recs environment."""

import json
import wave
from pathlib import Path

import pytest
from baccy import archive
from baccy.recs import files_being_written
from recs.recording.session_record import (
    AudioFileRecord,
    EventRecord,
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


@pytest.mark.parametrize("case", ["current", "legacy", "interrupted", "future"])
def test_restore_recorded_chain_without_sources(tmp_path: Path, case: str) -> None:
    root = tmp_path / "source"
    expected: dict[Path, bytes] = {}
    start = "2026-09-24T20:00:00Z"
    end = "2026-09-24T20:00:01Z"
    for index, name in enumerate(("first", "second")):
        log = root / name / "session-record.jsonl"
        writer = SessionRecordWriter(
            log,
            started_at=start,
            continued_from="../first/session-record.jsonl" if index else None,
        )
        try:
            event = AudioFileRecord(
                type="file_started",
                timestamp=start,
                stream_id=audio_stream_id("Mic", "Left"),
                path="take.wav",
                clock_id="mic",
                source_channels=[1],
                sample_rate=48000,
            )
            writer.write(event)
            path = log.parent / event.path
            with wave.open(str(path), "wb") as audio:
                audio.setparams((1, 2, 48000, 0, "NONE", ""))
                audio.writeframes(bytes([index, 0]) * 48000)
            expected[path.relative_to(root)] = path.read_bytes()
            writer.write(
                event.model_copy(
                    update={
                        "type": "file_finished",
                        "timestamp": end,
                        "quantity_count": 48000,
                    }
                )
            )
            if not index:
                writer.write(
                    EventRecord(
                        type="session_continued_at",
                        timestamp=end,
                        continued_at="../second/session-record.jsonl",
                    )
                )
            writer.write(SessionFooter(ended_at=end, duration_seconds=1))
        finally:
            writer.close()
        if index and case == "interrupted":
            log.write_bytes(log.read_bytes().rsplit(b"\n", 2)[0] + b'\n{"type":')
        if index and case in {"legacy", "future"}:
            records = [json.loads(line) for line in log.read_text().splitlines()]
            records[0]["version"] = 3 if case == "legacy" else 6
            records[2]["frame_count"] = records[2].pop("quantity_count")
            if case == "future":
                records[2]["type"] = "new_media"
                del expected[path.relative_to(root)]
            log.write_text("".join(json.dumps(r) + "\n" for r in records))
        expected[log.relative_to(root)] = log.read_bytes()

    description = root / "recorder.json"
    description.write_text(
        json.dumps(
            {
                "version": 1,
                "host": "recs",
                "run": "evening",
                "files": [{"role": "session", "path": "first"}],
            }
        )
    )
    package = tmp_path / "archive"
    partial = case in {"interrupted", "future"}
    assert archive.create(package, [description]).incomplete == partial
    root.rename(tmp_path / "offline")
    moved = package.rename(tmp_path / "moved")
    destination = tmp_path / "restored"
    assert archive.restore(moved, destination).incomplete == partial
    restored = destination / "1"
    assert {
        p.relative_to(restored): p.read_bytes()
        for p in restored.rglob("*")
        if p.is_file()
    } == expected
