"""Run from cntrl with enge and sibling safaz and baccy sources."""

import json
from pathlib import Path

import numpy as np
import pytest
import soundfile
from baccy import archive
from cntrl.emulator.host_midi import HostMidi
from enge import delivery, effects
from enge.performance import MidiConverter
from enge.sample_instrument import OfflineSampler, prepare, prepare_trace
from middy import codecs, messages
from reccy.runtime.files import write_record
from safaz.model import SfzCompileResult, SfzMidiBindingRequest
from safaz.reader import read
from ufor import audio_effects
from ufor.contribution import Contribution, ContributionFile
from ufor.events import Release, Trigger
from ufor.interface import ScoreReference


@pytest.mark.parametrize("unsupported", [False, True])
def test_controller_plays_imported_instrument(
    tmp_path: Path, unsupported: bool
) -> None:
    sample = tmp_path / "tone.wav"
    rate = 48_000
    signal = np.sin(np.arange(rate) * 440 * 2 * np.pi / rate) * 0.25
    soundfile.write(sample, signal, rate, subtype="FLOAT")
    path = tmp_path / "instrument.sfz"
    extra = " unknown_opcode=12" if unsupported else ""
    path.write_text(f"<region> sample=tone.wav key=69 ampeg_release=0.01{extra}\n")
    imported = read(
        path,
        midi_binding=SfzMidiBindingRequest(
            instrument=ScoreReference(path="instrument.toml"),
            part="main",
            repeated_key_release="oldest",
        ),
    )
    assert imported.complete is not unsupported
    assert imported.readiness().ok
    assert bool(imported.readiness().warnings) == unsupported
    score = imported.instrument
    assert score is not None and imported.binding is not None
    converter = MidiConverter(
        source="cntrl", binding=imported.binding, instrument=score
    )
    host = HostMidi(False, False)
    decoder = codecs.Decoder()
    events = []
    for tick, data in [
        (0, b"\x90\x45\x7f"),
        (12000, b"\x90\x45\x40"),
        (24000, b"\x80\x45\x00"),
        (36000, b"\x80\x45\x00"),
    ]:
        (packet,) = host.packets(data)
        (message,) = decoder.feed(packet)
        assert isinstance(message, messages.Message)
        events.extend(converter.feed(message, tick=tick, ordinal=0))
    first, second, off1, off2 = events
    assert isinstance(first, Trigger) and isinstance(second, Trigger)
    assert isinstance(off1, Release) and isinstance(off2, Release)
    assert first.key == second.key == 69
    assert first.trigger_id != second.trigger_id
    assert first.trigger_id == off1.trigger_id
    assert second.trigger_id == off2.trigger_id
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
    first_peak = np.max(abs(rendered[:12000]))
    assert 0 < np.max(abs(rendered[26000:35000])) < first_peak
    assert np.max(abs(rendered[42000:])) < 1e-6
    _check_effects(rendered)
    _check_archive(tmp_path, imported, output)


def _check_effects(audio: np.ndarray) -> None:
    target = {"name": "fx", "parameter": "gain_db"}
    graph = audio_effects.EffectGraph.model_validate(
        {
            "scope": "master",
            "inputs": [
                {
                    "name": "main",
                    "channels": ["left", "right"],
                    "source": {"kind": "main"},
                }
            ],
            "processors": [{"name": "fx", "kind": "gain", "gain_db": -6}],
            "connections": [
                {
                    "processor": "fx",
                    "port": p,
                    "source": {"kind": "input", "input": "main"},
                }
                for p in audio_effects.processor_ports(audio_effects.Gain(name="fx"))
            ],
            "output": {"kind": "processor", "processor": "fx"},
            "maximum_block_frames": 48000,
            "envelfos": {"motion": {"kind": "lfo", "shape": "square", "rate": 3}},
            "bindings": [{"kind": "envelfo", "name": "motion", "reference": "motion"}],
            "modulation": {
                "sources": [
                    {"name": "motion", "scope": "voice", "minimum": -1, "maximum": 1}
                ],
                "parameters": [
                    {
                        "target": target,
                        "unit": "db",
                        "scope": "voice",
                        "minimum": -12,
                        "maximum": 0,
                        "default": -6,
                    }
                ],
                "routes": [
                    {
                        "name": "motion",
                        "source": "motion",
                        "target": target,
                        "unit": "db",
                        "operation": "add",
                        "points": [
                            {"input": -1, "amount": -3},
                            {"input": 1, "amount": 3},
                        ],
                    }
                ],
            },
        }
    )
    prepared = effects.prepare(graph, 48000)
    whole = effects.OfflineEffects(prepared).advance({"main": audio}, [], 0, 48000)
    split = effects.OfflineEffects(prepared)
    parts = [
        split.advance({"main": audio[a:b]}, [], a, b)
        for a, b in [(0, 23999), (23999, 24001), (24001, 48000)]
    ]
    np.testing.assert_allclose(np.concatenate(parts), whole, rtol=0, atol=1e-7)
    assert not np.allclose(whole, audio)


def _check_archive(root: Path, imported: SfzCompileResult, output: Path) -> None:
    write_record(root / "import.json", imported)
    audio, rate = soundfile.read(output, always_2d=True)
    assert rate == 48000
    measured = delivery.measure(audio)
    assert measured.true_peak_dbtp is not None and measured.integrated_lufs is not None
    write_record(root / "delivery.json", measured)
    manifest = root / "reference.json"
    write_record(
        manifest,
        Contribution(
            version=1,
            host="safaz",
            run="reference",
            files=[
                ContributionFile(role="render", path=output.name),
                ContributionFile(role="observation", path="import.json"),
                ContributionFile(role="observation", path="delivery.json"),
            ],
        ),
    )
    package = root / "show"
    assert not archive.create(package, [manifest]).incomplete
    archive.verify(package)
    assert (
        delivery.Report.model_validate_json((package / "1/delivery.json").read_bytes())
        == measured
    )
    saved = json.loads((package / "1/import.json").read_bytes())
    assert saved["unimplemented"] == [
        i.model_dump(mode="json") for i in imported.unimplemented
    ]
    assert (package / "1/performance.wav").read_bytes() == output.read_bytes()
