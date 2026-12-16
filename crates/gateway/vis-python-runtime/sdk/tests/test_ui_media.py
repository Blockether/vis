"""Run the shared media requests against the local SDK rules."""

import base64
import json

import pytest
from blockether.vis import _contracts
from blockether.vis._ui_runtime import (
    canvas_value,
    expand_edges,
    probe_media,
    source_fields,
)
from sdk_paths import CONTRACT

FIXTURE = CONTRACT / "fixtures/ui-media.json"
_FIXTURE = json.loads(FIXTURE.read_text(encoding="utf-8"))
# The gateway owns validation of canvas fields after the source has been encoded.
CASES = [
    case
    for case in _FIXTURE["cases"]
    if "canvas" not in case["request"] or "error" not in case["expect"]
] + _FIXTURE["arrow_cases"]


def _result(rule, request):
    if rule == "arrows":
        return expand_edges(
            {key: value for key, value in request.items() if key != "after"},
            request.get("after"),
            "after",
            "edges",
            "from",
            "canvas_card",
        ).get("edges")
    if request.get("type_only"):
        found = probe_media(rule, request["data"])
        return {"media_type": found} if found is not None else None
    if "picture" in request:
        return _contracts.read_picture(request["picture"])
    source = request.get("url", request.get("data"))
    fields = source_fields(rule, source, request.get("kind"), request.get("media_type"))
    if "canvas" in request:
        return canvas_value(
            "picture",
            dict(fields, **request["canvas"]),
            ["fit"],
        )
    return fields


@pytest.mark.parametrize("case", CASES, ids=lambda case: case["name"])
def test_media_rule(case):
    request = dict(case["request"])
    if isinstance(request.get("data"), str):
        request["data"] = base64.b64decode(request["data"], validate=True)
    if "repeat_bytes" in request:
        request["data"] = bytes(request.pop("repeat_bytes"))
    expected = case["expect"]
    if "error" in expected:
        with pytest.raises((ValueError, TypeError)) as caught:
            _result(case["rule"], request)
        assert type(caught.value).__name__ == expected["error"]["type"]
        if "message_prefix" in expected["error"]:
            assert str(caught.value).startswith(expected["error"]["message_prefix"])
        else:
            assert str(caught.value) == expected["error"]["message"]
    else:
        assert _result(case["rule"], request) == expected["value"]
