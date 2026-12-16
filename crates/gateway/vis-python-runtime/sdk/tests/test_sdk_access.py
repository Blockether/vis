"""Access requests have no effect without an enabled extension call."""

from blockether import vis
from blockether.vis import aio


def test_access_request_in_a_script_is_a_no_op():
    assert vis.access.request("network", "example.test:22") is None
    assert aio.access.request("exec", "ssh") is None
