"""Keep the generated extension reference's examples executable and host-free."""

import inspect
import re

import pytest
from blockether.vis import activity, extension_package
from sdk_paths import VIS


@pytest.mark.parametrize("module", [activity, extension_package])
def test_module_introductions_link_to_pages_of_the_manual(module):
    source = inspect.getdoc(module)
    manual = VIS / "resources/vis-docs"
    links = re.findall(r"https://vis\.blockether\.com/([a-z-]+)\.html", source)
    assert links
    for page in links:
        assert (manual / f"{page}.md").is_file(), page
