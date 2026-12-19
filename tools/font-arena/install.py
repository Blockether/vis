"""Install the pinned, unmodified OFL fonts outside the checkout."""
import concurrent.futures
import hashlib
import io
import json
import os
from pathlib import Path
import subprocess
import tarfile

root = Path(os.environ.get("ARENA_HOME", Path.home() / ".local/share/vis-font-arena"))
fonts = json.loads(Path(__file__).with_name("fonts.json").read_text())


def install(item):
    family, (version, digest, count) = item
    folder = root / "fonts" / family
    files = ["LICENSE"]
    for weight in ["400", "600"]:
        for subset in ["latin", "latin-ext"]:
            files.append(f"{family}-{subset}-{weight}-normal.woff2")
    files = files[:count]

    def matches(parts):
        return hashlib.sha256(b"".join(parts)).hexdigest() == digest

    if all((folder / f).exists() for f in files) and matches([(folder / f).read_bytes() for f in files]):
        return
    url = f"https://registry.npmjs.org/@fontsource/{family}/-/{family}-{version}.tgz"
    raw = subprocess.check_output(["curl", "-fsSL", "--retry", "2", url])
    with tarfile.open(fileobj=io.BytesIO(raw)) as archive:
        parts = [archive.extractfile(("package/" if f == "LICENSE" else "package/files/") + f).read() for f in files]
    if not matches(parts) or b"SIL OPEN FONT LICENSE Version 1.1" not in parts[0]:
        raise ValueError(f"Unverified font: {family}")
    folder.mkdir(parents=True, exist_ok=True)
    for name, part in zip(files, parts):
        (folder / name).write_bytes(part)


if __name__ == "__main__":
    with concurrent.futures.ThreadPoolExecutor(5) as pool:
        list(pool.map(install, fonts.items()))
    print(f"{len(fonts)} font families verified")
