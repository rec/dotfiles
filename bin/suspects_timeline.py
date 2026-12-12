"""Print a performance timeline using showCo's installed readers."""

import json
from datetime import UTC, datetime, timedelta
from fractions import Fraction
from pathlib import Path

import tyro
from pydantic import BaseModel, Field
from recs.recording import session_record
from showco.deployment.report_scan import safe_message
from showco.runtime.incidents import IncidentHistory
from ufor.broadcast import BroadcastScore
from ufor.codec import parse_score
from ufor.contribution import PlaybackSegment
from ufor.observations import Observation, PlaybackObservation, validate_order
from ufor.time import Timebase


class Timeline(BaseModel, frozen=True):
    archive: Path | None = None
    """Verify and read a baccy archive or restored directory."""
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
    journals = list(inputs.journals)
    histories = [inputs.incidents] if inputs.incidents else []
    if inputs.archive:
        from baccy.archive import verify

        inventory = verify(inputs.archive)
        for number, host in enumerate(inventory.hosts, 1):
            root = inputs.archive / str(number)
            contribution = host.contribution
            for issue in host.partial + host.missing + host.external:
                local.append(f"{contribution.host} incomplete: {safe_message(issue)}")
            if contribution.host == "recs":
                for filename in host.files:
                    if Path(filename).name == "session-record.jsonl" and not any(
                        p.startswith(f"{filename}: unsupported") for p in host.partial
                    ):
                        journals.append(root / filename)
            for entry in contribution.files:
                if entry.role != "observation" or entry.path not in host.files:
                    continue
                path = root / entry.path
                if contribution.host == "showco":
                    histories.append(path)
                elif contribution.host == "slyde":
                    run = read_slides(path)
                    dropped_slides(run, local)
                    if not contribution.playback:
                        native_slides(run, wall, local, None)
            for segment in contribution.playback:
                playback(contribution.host, segment, wall, local)
    for history_path in histories:
        history = IncidentHistory.model_validate_json(history_path.read_bytes())
        for incident in reversed(history.incidents):
            wall.append(
                (utc(incident.timestamp), f"showCo {safe_message(incident.message)}")
            )
    for number, path in enumerate(journals, 1):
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
        run = read_slides(inputs.slides)
        native_slides(run, wall, local, inputs.slides_zero)
        dropped_slides(run, local)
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


def read_slides(path: Path) -> dict[str, object]:
    run = json.loads(path.read_bytes())
    if run["format"] != "slyde-run" or run["version"] != 1:
        raise ValueError("Expected a version 1 slyde run report")
    return run


def dropped_slides(run: dict[str, object], local: list[str]) -> None:
    if dropped := run["dropped_observations"]:
        local.append(f"slyde dropped {dropped} observations")


def native_slides(
    run: dict[str, object],
    wall: list[tuple[datetime, str]],
    local: list[str],
    zero: str | None,
) -> None:
    clock = Timebase.model_validate(run["timebase"])
    observations = run["observations"]
    if not isinstance(observations, list):
        raise ValueError("Expected a list of slide observations")
    events = [
        PlaybackObservation.model_validate(e, extra="ignore") for e in observations
    ]
    validate_order(events, "slyde")
    for event in events:
        detail = f"slyde {event.action} playback={event.playback_tick}"
        record_tick(wall, local, zero, clock, event, detail)


def playback(
    host: str,
    segment: PlaybackSegment,
    wall: list[tuple[datetime, str]],
    local: list[str],
) -> None:
    positions = segment.session_ticks()
    session = segment.session_timebase
    if segment.anchor and session:
        local.append(
            f"{host} segment {segment.anchor.segment}: {session.name}, "
            f"uncertainty ticks {segment.anchor.uncertainty_ticks}"
        )
    for index, event in enumerate(segment.events):
        text = (
            f"{host} {safe_message(event.action)} playback={event.playback_tick} "
            f"{segment.timebase.name}@{event.tick} ordinal={event.ordinal}"
        )
        if positions is None or session is None:
            local.append(text)
        elif (
            session.name == "unix_ns"
            and session.rate.numerator == 1_000_000_000
            and session.rate.denominator == 1
        ):
            stamp = datetime(1970, 1, 1, tzinfo=UTC) + timedelta(
                microseconds=round(Fraction(positions[index], 1000))
            )
            wall.append((stamp, text))
        else:
            local.append(f"{text} {session.name}@{positions[index]}")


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
