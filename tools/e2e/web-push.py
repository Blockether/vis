#!/usr/bin/env python3
"""Check the gateway VAPID identity and refuse delivery to private addresses."""

import argparse
import base64
import json
import os
from pathlib import Path
import runpy
import stat
import tempfile

LIVE = runpy.run_path(str(Path(__file__).with_name("live-providers.py")))


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--binary", type=Path, default=LIVE["ROOT"] / "target/release/vis-micro")
    args = parser.parse_args()
    args.binary = args.binary.resolve(strict=True)
    args.config = "{}\n"
    with tempfile.TemporaryDirectory(prefix="vg-web-push-") as temp:
        state, user = Path(temp) / "state", Path(temp) / "user"
        with LIVE["gateway"](args, state, user) as host:
            identity = state / "web-push" / "vapid.p8"
            assert not identity.exists(), "startup must not create a VAPID key"
            push = host.send("/v1/devices")["push"]
            web = push["web_push"]
            assert web["is_available"] and web["source"] == "generated", web
            key = web["application_server_key"]
            public = base64.urlsafe_b64decode(key + "==")
            assert len(public) == 65 and public[0] == 4
            assert web["subject"] == "mailto:vis@localhost" and not web["missing"], web
            if os.name == "posix":
                assert stat.S_IMODE(identity.stat().st_mode) == 0o600
            (state / "relay.json").write_text('{"url":""}')
            push = host.send("/v1/devices")["push"]
            assert push["is_available"] and push["provider"] == "web", push
            token = json.dumps({"endpoint": "https://127.0.0.1/push", "keys": {
                "p256dh": key, "auth": base64.urlsafe_b64encode(bytes(16)).decode(),
            }})
            row = host.send("/v1/devices", {"platform": "web", "token": token})["device"]
            assert not row["is_relayed"] and "token" not in row, row
            host.send("/v1/devices", {"platform": "web", "token": "invalid-subscription"})
            results = host.send("/v1/devices/actions/test", {})["results"]
            reasons = {row["reason"]: row["status"] for row in results if not row["is_delivered"]}
            assert reasons == {"endpoint-not-allowed": 0, "invalid-subscription": 400}, results
        with LIVE["gateway"](args, state, user, reuse=True,
                             extra_env={"VIS_WEB_PUSH_SUBJECT": "invalid"}) as host:
            web = host.send("/v1/devices")["push"]["web_push"]
            assert web["application_server_key"] == key, "the key changed after restart"
            assert not web["is_available"] and web["missing"] == ["subject"], web
    print("The gateway reused its owner-only VAPID identity and refused a private endpoint.")


if __name__ == "__main__":
    main()
