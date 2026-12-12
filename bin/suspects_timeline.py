"""Print a performance timeline using showCo's installed readers."""

import json
from datetime import UTC, datetime, timedelta
from pathlib import Path

import tyro
from pydantic import BaseModel, Field
from recs.recording import session_record
from showco.deployment.report_scan import safe_message
from showco.runtime.incidents import IncidentHistory
from ufor.broadcast import BroadcastScore
from ufor.codec import parse_score
from ufor.observations import Observation, PlaybackObservation, validate_order
from ufor.time import Timebase


class Timeline(BaseModel, frozen=True):
    journals: list[Path] = Field(default_factory=list)
    """Recs session journals, in continuation order."""
    incidents: Path | None = None
    """ShowCo incidents.json for the performance."""
    slides: Path | None = None
    """Slyde run report, version 1."""
    slides_zero: str | None = None
    """Observed ISO 8601 instant of elapsed slide tick zero, with UTC offset."""
    broadcast: Path | None = None
    """A uFor broadcast score containing an aired run."""
    broadcast_zero: str | None = None
    """Observed ISO 8601 instant of broadcast tick zero, with UTC offset."""


def main() -> None:
    print(report(tyro.cli(Timeline)))


def report(inputs: Timeline) -> str:
    wall: list[tuple[datetime, str]] = []
    local: list[str] = []
    if inputs.incidents:
        history = IncidentHistory.model_validate_json(inputs.incidents.read_bytes())
        for incident in reversed(history.incidents):
            wall.append(
                (utc(incident.timestamp), f"showCo {safe_message(incident.message)}")
            )
    for number, path in enumerate(inputs.journals, 1):
        entries, errors = session_record.read_entries(path)
        source = f"recs[{number}]"
        local.extend(f"{source} incomplete: {safe_message(e)}" for e in errors)
        for entry in entries:
            if isinstance(entry, session_record.ClockRecord):
                observation = entry.observation
                a, b = observation.source, observation.session
                local.append(
                    f"{source} segment {observation.segment}: {a.timebase}@{a.tick}"
                    f" paired with {b.timebase}@{b.tick}, "
                    f"uncertainty ticks {observation.uncertainty_ticks}"
                )
                continue
            if isinstance(entry, session_record.AudioTimelineRecord):
                local.extend(
                    f"{source} {entry.clock_id} {entry.stream_id} "
                    f"gap [{g.start}, {g.end}) {g.reason}"
                    for g in entry.gaps
                )
                continue
            detail = entry.type
            if isinstance(entry, session_record.SessionHeader):
                stamp = entry.started_at
                detail += f" {entry.session_id or path.parent.name}"
            elif isinstance(entry, session_record.SessionFooter):
                stamp = entry.ended_at
            else:
                stamp = entry.timestamp
                if isinstance(entry, session_record.WarningRecord):
                    detail += f" {entry.message}"
                elif isinstance(entry, session_record.EventRecord):
                    detail += f" {entry.source or ''} {entry.reason or ''}"
                else:
                    detail += f" {entry.stream_id} {entry.path}"
            wall.append(
                (utc(datetime.fromisoformat(stamp)), f"{source} {safe_message(detail)}")
            )
    if inputs.slides:
        run = json.loads(inputs.slides.read_bytes())
        if run["format"] != "slyde-run" or run["version"] != 1:
            raise ValueError("Expected a version 1 slyde run report")
        clock = Timebase.model_validate(run["timebase"])
        events = [
            PlaybackObservation.model_validate(e, extra="ignore")
            for e in run["observations"]
        ]
        validate_order(events, "slyde")
        for event in events:
            detail = f"slyde {event.action} playback={event.playback_tick}"
            record_tick(wall, local, inputs.slides_zero, clock, event, detail)
        if run["dropped_observations"]:
            local.append(f"slyde dropped {run['dropped_observations']} observations")
    if inputs.broadcast:
        score = (
            BroadcastScore.model_validate_json(inputs.broadcast.read_bytes())
            if inputs.broadcast.suffix == ".json"
            else parse_score(inputs.broadcast.read_text())
        )
        if not isinstance(score, BroadcastScore) or score.body.aired is None:
            raise ValueError("Expected a broadcast score with an aired run")
        for item in score.body.aired.events:
            record_tick(
                wall,
                local,
                inputs.broadcast_zero,
                score.timebase,
                item,
                f"broadcast {item.section} {item.action}",
            )
    if not wall and not local:
        raise ValueError("No performance observations supplied")
    lines = ["UTC observations"]
    for timestamp, description in sorted(wall, key=lambda x: x[0]):
        lines.append(f"{timestamp.isoformat(timespec='microseconds')} {description}")
    if local:
        lines.extend(["", "Native positions and evidence", *local])
    return "\n".join(lines)


def utc(stamp: datetime) -> datetime:
    if stamp.utcoffset() is None:
        raise ValueError("Timestamp must include a UTC offset")
    return stamp.astimezone(UTC)


def record_tick(
    wall: list[tuple[datetime, str]],
    local: list[str],
    zero: str | None,
    clock: Timebase,
    event: Observation,
    detail: str,
) -> None:
    text = f"{safe_message(detail)} {clock.name}@{event.tick} ordinal={event.ordinal}"
    if zero is None:
        local.append(text)
        return
    elapsed = event.elapsed(clock)
    stamp = utc(datetime.fromisoformat(zero)) + timedelta(
        microseconds=round(elapsed * 1_000_000)
    )
    wall.append((stamp, text))


if __name__ == "__main__":
    main()
