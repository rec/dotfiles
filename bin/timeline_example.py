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
