"""Write the SDK parity fixture for the Swift Shortcuts core.

Run `uv run python ../../apps/vis-companion/native/shortcuts/scripts/sdk_parity.py`
in `packages/vis-agent`, so that the script uses the SDK of this checkout.
The fixture holds the prompts, schema text and problems that the Python SDK's
response contract gives. `VisShortcutsCoreTests` checks the Swift contract against it.
"""

from pathlib import Path
from runpy import run_path


def main():
    script = Path(__file__).resolve()
    helper = script.parents[5] / "packages/vis-agent/tests/shortcuts_sdk_parity.py"
    target = script.parents[1] / "Tests/VisShortcutsCoreTests/Fixtures/sdk-parity.json"
    target.write_text(run_path(str(helper))["fixture_json"](), encoding="utf-8")
    print(f"wrote {target}")


if __name__ == "__main__":
    main()
