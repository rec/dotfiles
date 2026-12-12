"""Run from cntrl with the safaz reference environment."""

from pathlib import Path

import numpy as np
import soundfile
from cntrl.emulator.host_midi import HostMidi
from enge.performance import MidiConverter
from enge.sample_instrument import OfflineSampler, prepare, prepare_trace
from middy import codecs, messages
from safaz.model import SfzMidiBindingRequest
from safaz.reader import read
from ufor.events import Release, Trigger
from ufor.interface import ScoreReference


def test_controller_plays_imported_instrument(tmp_path: Path) -> None:
    sample = tmp_path / "tone.wav"
    rate = 48_000
    signal = np.sin(np.arange(rate) * 440 * 2 * np.pi / rate) * 0.25
    soundfile.write(sample, signal, rate, subtype="FLOAT")
    path = tmp_path / "instrument.sfz"
    path.write_text("<region> sample=tone.wav key=69 ampeg_release=0.01\n")
    imported = read(
        path,
        midi_binding=SfzMidiBindingRequest(
            instrument=ScoreReference(path="instrument.toml"),
            part="main",
            repeated_key_release="oldest",
        ),
    )
    assert imported.complete, imported.unimplemented
    score = imported.instrument
    assert score is not None and imported.binding is not None
    converter = MidiConverter(
        source="cntrl", binding=imported.binding, instrument=score
    )
    host = HostMidi(False, False)
    decoder = codecs.Decoder()
    events = []
    for tick, data in [(0, b"\x90\x45\x7f"), (24000, b"\x80\x45\x00")]:
        (packet,) = host.packets(data)
        (message,) = decoder.feed(packet)
        assert isinstance(message, messages.Message)
        events.extend(converter.feed(message, tick=tick, ordinal=0))
    start, stop = events
    assert isinstance(start, Trigger) and isinstance(stop, Release)
    assert start.key == 69 and start.trigger_id == stop.trigger_id
    decoded, sample_rate = soundfile.read(sample, always_2d=True)
    assert sample_rate == rate
    instrument = prepare(score, {score.assets[0].name: decoded})
    actions = prepare_trace(score.body, events, seed=0).actions
    audio = OfflineSampler(instrument, "numpy").advance(list(actions), 0, rate)
    output = tmp_path / "performance.wav"
    soundfile.write(output, audio, rate, subtype="FLOAT")
    rendered, frequency = soundfile.read(output, always_2d=True)
    assert frequency == rate and len(rendered) == rate
    peak = np.argmax(abs(np.fft.rfft(rendered[:24000, 0])))
    assert peak * 2 == 440
    assert np.max(abs(rendered[30000:])) < 1e-6
