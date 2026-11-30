"""Build the Python SDK reference from the public exports."""

import re
import sys
from pathlib import Path
from types import ModuleType
from unittest.mock import patch

import pdoc
from blockether import vis
from pdoc import doc_pyi


def exports(module):
    """Resolve lazy exports before pdoc reads the module dictionary."""
    for name in module.__all__:
        value = getattr(module, name)
        vars(module)[name] = value
        yield value


modules = [vis, *(value for value in exports(vis) if isinstance(value, ModuleType))]
for module in modules[1:]:
    list(exports(module))

# The aio package documents async entities. Its operation modules share the
# reference pages of the sync modules.
public = "|".join(re.escape(module.__name__) for module in modules)
pdoc.render.configure(
    docformat="google",
    show_source=False,
    template_directory=Path(__file__).parent,
    footer_text="Vis Python SDK · development API",
    favicon="/favicon.ico",
)
find_stub_file = doc_pyi.find_stub_file


def reference_stub(module_name):
    """Use runtime signatures for aio because its stub imports stub-only modules."""
    return None if module_name == vis.aio.__name__ else find_stub_file(module_name)


with patch.object(doc_pyi, "find_stub_file", reference_stub):
    pdoc.pdoc(vis.__name__, rf"!(?!(?:{public})$)", output_directory=Path(sys.argv[1]))
