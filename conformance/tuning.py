"""Run from tuney with its locked environment."""

from fractions import Fraction
from math import log2
from pathlib import Path

import pytest
from arpeg.ports import PerformancePorts
from arpeg.tuning import PreparedTuning
from middy import codecs
from middy.messages import SysEx
from middy.tuning import BulkDump, Pitch, decode
from tuney.midi.tuning_dump import tuning_dump
from tuney.scale.ratios import Ratios
from tuney.scale.scale import Scale
from tuney.scale.tuning import Tuning, TuningSource
from ufor import tuning
from ufor.arpeggiator import Arpeggiator, Grid, PitchRegister, Transposition


@pytest.mark.parametrize("period", ["2/1", "5/2"])
def test_scala_fifth_survives_midi_tuning_dump(tmp_path: Path, period: str) -> None:
    path = tmp_path / "fifth.scl"
    path.write_text(f"Perfect fifth and period\n3\n3/2\n7/4\n{period}\n")
    ratios = Ratios.read_scala_file(path)
    selected = Tuning(type=TuningSource.ratios, ratios=ratios)
    packet = bytes(tuning_dump(Scale(), selected).bytes())
    (sysex,) = codecs.Decoder().feed(packet)
    assert isinstance(sysex, SysEx)
    decoded = decode(sysex)
    assert decoded is not None and isinstance(decoded.message, BulkDump)
    fifth = decoded.message.table.values[70]
    assert isinstance(fifth, Pitch)
    assert fifth.frequency_hz == pytest.approx(660, abs=0.002)
    assert codecs.encode(decoded.message) == packet

    body = Arpeggiator(
        rhythm=Grid(step="1 beat"),
        tuning=tuning.Tuning(source=ratios.definition),
        bend_range=2,
    )
    ports = PerformancePorts(
        gate=Fraction(1),
        density=Fraction(1),
        tuning=PreparedTuning.prepare(body),
        transposition=Transposition(semitones=1),
        register_limits=PitchRegister(high=77, boundary="error"),
    )
    with pytest.raises(RuntimeError, match="outside configured MIDI limits"):
        ports.realize_pitch(70)
    ports.register_limits = PitchRegister(high=77, boundary="fold")
    realized = ports.realize_pitch(70)
    assert realized is not None
    frequency = 660 * 2 ** (1 / 12) / float(Fraction(period))
    expected = 69 + 12 * log2(frequency / 440)
    assert realized.key == round(expected)
    assert realized.tuning_semitones == pytest.approx(expected - round(expected))
    encoded = Pitch.from_cents(
        note=realized.key, cents=realized.tuning_semitones * 100
    ).pitch
    assert encoded == Pitch.from_frequency(frequency_hz=frequency).pitch
