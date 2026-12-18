"""Write the SDK contract fixture for the Swift Shortcuts core.

From the Vis root, run `uv run --with "$(tools/sdk-source)" python SCRIPT`.
Use this file as SCRIPT.
The fixture holds the prompts, schema text and problems that the Python SDK's
response contract gives. `VisShortcutsCoreTests` checks the Swift contract against it.
"""

import subprocess
from pathlib import Path
from runpy import run_path


def main():
    script = Path(__file__).resolve()
    root = script.parents[5]
    sdk = Path(subprocess.check_output([root / "tools/sdk-source"], text=True).strip())
    helper = sdk / "tests/shortcuts_sdk_parity.py"
    target = script.parents[1] / "Tests/VisShortcutsCoreTests/Fixtures/sdk-contract.json"
    target.write_text(run_path(str(helper))["fixture_json"](), encoding="utf-8")
    print(f"wrote {target}")


if __name__ == "__main__":
    main()
