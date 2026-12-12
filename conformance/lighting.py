"""Exercise the actual showCo client and lyte handler without devices."""

import json
from pathlib import Path
from unittest.mock import patch

from lyte import animation
from lyte.installation_config import load_installation
from lyte.installation_playback import InstallationPlayback
from lyte.twinkly.frame import frame_payload
from reccy.protocol import ipc, rpc
from showco.runtime.lyte import LyteClient
from tinkly.frame import frame_packets
from ufor.library import Library


def test_showco_light_test_crosses_packet_boundary() -> None:
    config = load_installation(Path("examples/installation.toml"))
    player = InstallationPlayback(config, Library([]), {"left": 301})
    client = LyteClient(enabled=True)

    def send(command: str, **params: object) -> str | dict[str, object]:
        request = rpc.Request.model_validate_json(
            rpc.Request(command=command, params=params).model_dump_json()
        )
        result = player.command(request.command, request.params)
        if isinstance(result, ipc.Error):
            raise rpc.RemoteError(result)
        return json.loads(json.dumps(result))

    with patch.object(rpc.Client, "call", side_effect=send):
        assert client.test().ok
        assert player.selected_test is not None
        assert player.selected_test.level == 30
        assert player.selected_test.duration == 1
        player.render(0)
        [(name, frame)] = player.render(0.5)
        assert name == "left"
        packets = list(frame_packets("AAAAAAAAAAA=", frame_payload(frame)))
        assert [(h[-1], len(p)) for h, p in packets] == [(0, 900), (1, 3)]
        assert b"".join(p for _, p in packets) == bytes([76]) * 903
        assert player.active_test is not None
        assert player.active_test.render(animation.Device(led_count=301), 1.01) is None
        player.command("blackout", {})
        blocked = client.test()
        assert not blocked.ok and "blackout" in blocked.message
        player = InstallationPlayback(
            config.model_copy(update={"twinkly": {}, "wled": {}}), Library([]), {}
        )
        unavailable = client.test()
        assert not unavailable.ok and "pixel outputs" in unavailable.message

    with patch.object(rpc.Client, "call", return_value={"state": "queued"}):
        assert not client.test().ok
