"""Exercise the showCo light test request without an installation."""

from lyte.animation import Device
from lyte.runtime_control import ActiveLightTest, LightTestCommand, light_test_command
from lyte.twinkly.frame import frame_payload
from tinkly.frame import frame_packets


def test_showco_light_test_crosses_packet_boundary() -> None:
    command = light_test_command({"level": 30.0, "duration": 1.0})
    assert isinstance(command, LightTestCommand)
    active = ActiveLightTest(command=command, started_at=0)
    device = Device(led_count=301)
    frame = active.render(device, 0.5)
    assert frame is not None
    packets = list(frame_packets("AAAAAAAAAAA=", frame_payload(frame)))
    assert [(h[-1], len(p)) for h, p in packets] == [(0, 900), (1, 3)]
    assert b"".join(p for _, p in packets) == bytes([76]) * 903
    assert active.render(device, 1.01) is None
