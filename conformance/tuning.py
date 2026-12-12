"""Run from tuney with its locked environment."""

from pathlib import Path

import pytest
from middy import codecs
from middy.messages import SysEx
from middy.tuning import BulkDump, Pitch, decode
from tuney.midi.tuning_dump import tuning_dump
from tuney.scale.ratios import Ratios
from tuney.scale.scale import Scale
from tuney.scale.tuning import Tuning, TuningSource


def test_scala_fifth_survives_midi_tuning_dump(tmp_path: Path) -> None:
    path = tmp_path / "fifth.scl"
    path.write_text("Perfect fifth and octave\n2\n3/2\n2/1\n")
    tuning = Tuning(type=TuningSource.ratios, ratios=Ratios.read_scala_file(path))
    packet = bytes(tuning_dump(Scale(), tuning).bytes())
    (sysex,) = codecs.Decoder().feed(packet)
    assert isinstance(sysex, SysEx)
    decoded = decode(sysex)
    assert decoded is not None and isinstance(decoded.message, BulkDump)
    fifth = decoded.message.table.values[70]
    assert isinstance(fifth, Pitch)
    assert fifth.frequency_hz == pytest.approx(660, abs=0.002)
    assert codecs.encode(decoded.message) == packet
