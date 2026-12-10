"""Prompt audit — see what the system prompt holds and decide about each part.

The gateway answers `GET /v1/sessions/:sid/prompt` with the stable system messages
of a session, part by part. Vis owns the common rules (`vis`). Other owners
include the runtime (`runtime:<id>`), extensions, the project, the session, and
turn rules. This extension reads that answer for each
runtime and role, keeps an audited baseline, and opens a local HTML page. The
page and this extension share one loopback server, so a change that a person
asks for in the page is in the ledger at once. The model reads the open changes
with `prompt_audit.requests()`, applies each one in the source of its part, and
closes it with `prompt_audit.resolve()`.

Files, in the project, tracked with the code:

    .vis/prompt-audit/baseline.json    the audited parts of each variant
    .vis/prompt-audit/decisions.jsonl  one decision per line, append-only

A part key is `owner | label`, so a part keeps its key when another part moves.
The digest of the text tells if a part changed after its decision.
"""

import base64
import asyncio
import contextvars
import hashlib
import json
import re
import secrets
import threading
import time
from dataclasses import asdict, dataclass, field
from http.server import BaseHTTPRequestHandler, ThreadingHTTPServer
from pathlib import Path
from urllib.parse import parse_qs, urlparse

from blockether import vis

VERDICTS = ("keep", "rewrite", "move", "question")
AUDIENCES = ("leader", "subagent")
_PAGE = Path(__file__).with_name("prompt_audit.html")
# The page wears the Blockether Light theme and the font of the Companion app.
_COMPANION = Path(__file__).resolve().parents[2] / "apps" / "vis-companion"
_THEMES = _COMPANION / "src" / "lib" / "themes.generated.css"
_LOGO = _COMPANION / "public" / "vis-logo.png"
_FONT = _COMPANION / "node_modules" / "@fontsource-variable" / "jetbrains-mono" / "files" / "jetbrains-mono-latin-wght-normal.woff2"


@dataclass(frozen=True)
class PromptPart:
    """One part of one system message. `key` is `owner | label`; `status` compares the
    part with the audited baseline: `new`, `changed` or `same`."""

    key: str
    message: str
    owner: str
    label: str
    tokens: int
    chars: int
    digest: str
    content: str = field(repr=False)
    path: str | None = None
    audience: str | None = None
    status: str = "new"


@dataclass(frozen=True)
class PromptSnapshot:
    """The system prompt of one variant: a runtime, a role and the interactive flag."""

    variant: str
    runtime: str
    audience: str
    interactive: bool
    tokens: int
    chars: int
    digest: str
    parts: tuple[PromptPart, ...]
    runtimes: tuple[str, ...]

    def by_owner(self) -> dict[str, int]:
        """Tokens per owner, largest first."""
        totals: dict[str, int] = {}
        for part in self.parts:
            totals[part.owner] = totals.get(part.owner, 0) + part.tokens
        return dict(sorted(totals.items(), key=lambda kv: -kv[1]))


@dataclass(frozen=True)
class Decision:
    """One decision about one part. `digest` is the text that the decision is about;
    when the part changes, the decision is `stale`. `resolved` names the commit or
    the note that closed it."""

    id: str
    at: int
    by: str
    key: str
    variant: str
    digest: str
    verdict: str
    note: str
    resolved: str | None = None
    stale: bool = False


@dataclass(frozen=True)
class ChangeRequest:
    """One open decision with the part that it is about, ready to apply. `path` is the
    source file when the gateway knows it; if it is absent, find the text of `owner`
    in the code. `content` is the text of the part now. `stale` tells that the text
    changed after the request, or that the part is gone."""

    id: str
    key: str
    owner: str
    label: str
    path: str | None
    variant: str
    verdict: str
    note: str
    stale: bool
    content: str = field(repr=False)


@dataclass(frozen=True)
class AuditPage:
    """The local page. Open `url` in a browser; it holds a private token."""

    url: str
    variants: tuple[str, ...]
    open_decisions: int


@dataclass(frozen=True)
class Drift:
    """Parts that differ from the audited baseline, per variant."""

    variant: str
    new: tuple[str, ...]
    changed: tuple[str, ...]
    removed: tuple[str, ...]

    @property
    def is_clean(self) -> bool:
        return not (self.new or self.changed or self.removed)


def _home() -> Path:
    path = vis.context.session_root() / ".vis" / "prompt-audit"
    path.mkdir(parents=True, exist_ok=True)
    return path


def _variant(runtime: str, audience: str, interactive: bool) -> str:
    return f"{runtime}/{audience}/{'interactive' if interactive else 'cli'}"


def _read_baseline() -> dict:
    path = _home() / "baseline.json"
    return json.loads(path.read_text()) if path.exists() else {}


def _raw_prompt(runtime: str | None, audience: str | None, interactive: bool | None) -> dict:
    query = {}
    if runtime:
        query["runtime"] = runtime
    if audience:
        query["audience"] = audience
    if interactive is not None:
        query["interactive"] = "true" if interactive else "false"
    routes = vis.context.routes()
    sid = vis.Session.current().id
    reader = getattr(routes, "get_session_prompt", None)
    if reader is not None:
        return reader(sid, query=query)
    # An SDK older than the route: the same request through the generic door.
    response = routes._client._request("GET", "/v1/sessions/:sid/prompt", path={"sid": sid}, query=query)
    return response.json()


def _snapshot(raw: dict, baseline: dict) -> PromptSnapshot:
    runtime = raw["runtime"]["id"]
    variant = _variant(runtime, raw["audience"], raw["interactive"])
    audited = baseline.get(variant, {}).get("parts", {})
    parts = []
    for message in raw["messages"]:
        for part in message["parts"]:
            key = f"{part['owner']} | {part['label']}"
            before = audited.get(key)
            status = "new" if before is None else ("same" if before["digest"] == part["digest"] else "changed")
            parts.append(
                PromptPart(
                    key=key,
                    message=message["tag"],
                    owner=part["owner"],
                    label=part["label"],
                    tokens=part["tokens"],
                    chars=part["chars"],
                    digest=part["digest"],
                    content=part["content"],
                    path=part.get("path"),
                    audience=part.get("audience"),
                    status=status,
                )
            )
    return PromptSnapshot(
        variant=variant,
        runtime=runtime,
        audience=raw["audience"],
        interactive=raw["interactive"],
        tokens=raw["tokens"],
        chars=raw["chars"],
        digest=raw["digest"],
        parts=tuple(parts),
        runtimes=tuple(raw["runtimes"]),
    )


def _decisions(parts_by_key: dict[str, str] | None = None) -> list[Decision]:
    path = _home() / "decisions.jsonl"
    if not path.exists():
        return []
    rows: dict[str, dict] = {}
    for line in path.read_text().splitlines():
        if not line.strip():
            continue
        row = json.loads(line)
        if row.get("type") == "resolve":
            if row["id"] in rows:
                rows[row["id"]]["resolved"] = row["note"]
            continue
        rows[row["id"]] = row
    out = []
    for row in rows.values():
        current = (parts_by_key or {}).get(row["key"])
        out.append(
            Decision(
                id=row["id"],
                at=row["at"],
                by=row["by"],
                key=row["key"],
                variant=row["variant"],
                digest=row["digest"],
                verdict=row["verdict"],
                note=row.get("note", ""),
                resolved=row.get("resolved"),
                stale=current is not None and current != row["digest"],
            )
        )
    return out


def _append(row: dict) -> None:
    with (_home() / "decisions.jsonl").open("a", encoding="utf-8") as handle:
        handle.write(json.dumps(row, ensure_ascii=False, sort_keys=True) + "\n")


class PromptAudit:
    """Read the system prompt of this session per runtime and role, and keep the audit."""

    async def snapshot(
        self, runtime: str | None = None, audience: str = "leader", interactive: bool | None = None
    ) -> PromptSnapshot:
        """The system prompt of one variant, each part with its owner and its status
        against the audited baseline. `runtime` is the id of a runtime that this
        gateway has; absent uses the runtime of this session."""
        return _snapshot(_raw_prompt(runtime, audience, interactive), _read_baseline())

    async def snapshots(self) -> tuple[PromptSnapshot, ...]:
        """Each variant that this gateway can render: every available runtime, as
        leader and as subagent, for this session's interactive flag."""
        first = await self.snapshot()
        out = [first]
        for runtime in first.runtimes:
            for audience in AUDIENCES:
                if (runtime, audience) != (first.runtime, first.audience):
                    out.append(await self.snapshot(runtime, audience, first.interactive))
        return tuple(out)

    async def drift(self) -> tuple[Drift, ...]:
        """What changed since the last accepted baseline, per variant."""
        baseline = _read_baseline()
        out = []
        for snap in await self.snapshots():
            audited = baseline.get(snap.variant, {}).get("parts", {})
            keys = {p.key for p in snap.parts}
            out.append(
                Drift(
                    variant=snap.variant,
                    new=tuple(p.key for p in snap.parts if p.status == "new"),
                    changed=tuple(p.key for p in snap.parts if p.status == "changed"),
                    removed=tuple(sorted(set(audited) - keys)),
                )
            )
        return tuple(out)

    async def accept(self, note: str = "") -> tuple[str, ...]:
        """Store the current parts of each variant as the audited baseline. Returns the
        variants. Run it after the person accepts the page or after a prompt change
        that the decisions asked for."""
        baseline = _read_baseline()
        for snap in await self.snapshots():
            baseline[snap.variant] = {
                "at": int(time.time()),
                "digest": snap.digest,
                "tokens": snap.tokens,
                "note": note,
                "parts": {p.key: {"digest": p.digest, "tokens": p.tokens, "owner": p.owner} for p in snap.parts},
            }
        (_home() / "baseline.json").write_text(json.dumps(baseline, indent=2, sort_keys=True) + "\n")
        return tuple(baseline)

    async def decide(self, key: str, verdict: str, note: str = "", variant: str | None = None) -> Decision:
        """Record a decision of the model about the part `key` (`owner | label`)."""
        return _decide(await self.snapshot(), key, verdict, note, variant, by="agent")

    async def decisions(self, open_only: bool = True) -> tuple[Decision, ...]:
        """The decisions of the ledger, oldest first. `open_only` drops resolved ones.
        A `stale` decision is about text that has changed since."""
        current = {p.key: p.digest for p in (await self.snapshot()).parts}
        rows = _decisions(current)
        return tuple(d for d in rows if not (open_only and d.resolved))

    async def requests(self) -> tuple[ChangeRequest, ...]:
        """The open changes that a person or the model asked for, oldest first, each
        with its part. Apply each one in the source of the part, then close it with
        `resolve(id, "done in <sha>")`."""
        parts = {(s.variant, p.key): p for s in await self.snapshots() for p in s.parts}
        out = []
        for d in _decisions():
            if d.resolved:
                continue
            part = parts.get((d.variant, d.key))
            owner, _, label = d.key.partition(" | ")
            out.append(
                ChangeRequest(
                    id=d.id,
                    key=d.key,
                    owner=owner,
                    label=label,
                    path=part.path if part else None,
                    variant=d.variant,
                    verdict=d.verdict,
                    note=d.note,
                    stale=part is None or part.digest != d.digest,
                    content=part.content if part else "",
                )
            )
        return tuple(out)

    async def resolve(self, decision_id: str, note: str) -> Decision:
        """Close a decision, for example with `done in abc1234` or `rejected: why`."""
        known = {d.id: d for d in _decisions()}
        if decision_id not in known:
            raise KeyError(f"no decision {decision_id}")
        _append({"type": "resolve", "id": decision_id, "note": note, "at": int(time.time())})
        return {d.id: d for d in _decisions()}[decision_id]

    async def open(self) -> AuditPage:
        """Start the local page, or give its address again. The page reads the prompt
        live through this extension and writes each decision to the ledger."""
        server = _serve(contextvars.copy_context())
        snaps = await self.snapshots()
        return AuditPage(
            url=server.url,
            variants=tuple(s.variant for s in snaps),
            open_decisions=sum(1 for d in _decisions() if not d.resolved),
        )


def _decide(snap: PromptSnapshot, key: str, verdict: str, note: str, variant: str | None, by: str) -> Decision:
    if verdict not in VERDICTS:
        raise ValueError(f"verdict must be one of {', '.join(VERDICTS)}")
    part = next((p for p in snap.parts if p.key == key), None)
    if part is None:
        raise KeyError(f"no part {key!r} in {snap.variant}")
    row = {
        "id": hashlib.sha256(f"{key}{time.time_ns()}".encode()).hexdigest()[:10],
        "at": int(time.time()),
        "by": by,
        "key": key,
        "variant": variant or snap.variant,
        "digest": part.digest,
        "verdict": verdict,
        "note": note.strip(),
    }
    _append(row)
    return Decision(**row)


# The local server. One per extension worker; a reload starts a new one.

_LOCK = threading.Lock()
_SERVER: "_Server | None" = None


class _Server:
    def __init__(self, ctx: contextvars.Context) -> None:
        self.ctx = ctx
        self.token = secrets.token_urlsafe(18)
        self.httpd = ThreadingHTTPServer(("127.0.0.1", 0), _handler(self))
        self.url = f"http://127.0.0.1:{self.httpd.server_address[1]}/?t={self.token}"
        threading.Thread(target=self.httpd.serve_forever, name="prompt-audit", daemon=True).start()

    def call(self, fn):
        """Run `fn` with the Vis binding of the call that opened the page."""
        return self.ctx.copy().run(lambda: asyncio.run(fn()))


def _serve(ctx: contextvars.Context) -> _Server:
    global _SERVER
    with _LOCK:
        if _SERVER is None:
            _SERVER = _Server(ctx)
        else:
            _SERVER.ctx = ctx
        return _SERVER


async def _state_payload() -> dict:
    audit = PromptAudit()
    snaps = await audit.snapshots()
    current = {p.key: p.digest for p in snaps[0].parts}
    for snap in snaps[1:]:
        for p in snap.parts:
            current.setdefault(p.key, p.digest)
    baseline = _read_baseline()
    return {
        "at": int(time.time()),
        "variants": [
            asdict(s) | {"by_owner": s.by_owner(), "baseline_at": baseline.get(s.variant, {}).get("at")}
            for s in snaps
        ],
        "decisions": [asdict(d) for d in _decisions(current)],
        "verdicts": list(VERDICTS),
    }


def _page() -> str:
    """The page in the Blockether Light theme and the font of the Companion app, when the checkout has them."""
    css = _THEMES.read_text() if _THEMES.is_file() else ""
    light = re.search(r":root,\s*\[data-theme='blockether-light'\]\s*\{.*?\n\}", css, re.S)
    css = light.group(0) if light else ""
    if _FONT.is_file():
        font = base64.b64encode(_FONT.read_bytes()).decode()
        css += (
            "@font-face{font-family:'JetBrains Mono Variable';font-weight:100 800;"
            f"src:url(data:font/woff2;base64,{font}) format('woff2')}}"
        )
    return _PAGE.read_text().replace("/*VIS-THEME*/", css)


def _handler(server: _Server):
    class Handler(BaseHTTPRequestHandler):
        def log_message(self, *args):
            return

        def _ok(self, body: bytes, kind: str = "application/json", status: int = 200) -> None:
            self.send_response(status)
            self.send_header("Content-Type", kind)
            self.send_header("Cache-Control", "no-store")
            self.end_headers()
            self.wfile.write(body)

        def _authorized(self) -> bool:
            query = parse_qs(urlparse(self.path).query)
            given = self.headers.get("X-Audit-Token") or (query.get("t") or [""])[0]
            if secrets.compare_digest(given, server.token):
                return True
            self._ok(b'{"error":"forbidden"}', status=403)
            return False

        def do_GET(self):
            if not self._authorized():
                return
            route = urlparse(self.path).path
            if route == "/":
                self._ok(_page().encode(), "text/html; charset=utf-8")
            elif route == "/logo.png" and _LOGO.is_file():
                self._ok(_LOGO.read_bytes(), "image/png")
            elif route == "/api/state":
                try:
                    self._ok(json.dumps(server.call(_state_payload)).encode())
                except Exception as error:  # the page shows it; the server keeps running
                    self._ok(json.dumps({"error": f"{type(error).__name__}: {error}"}).encode(), status=502)
            else:
                self._ok(b'{"error":"not found"}', status=404)

        def do_POST(self):
            if not self._authorized():
                return
            route = urlparse(self.path).path
            length = int(self.headers.get("Content-Length") or 0)
            body = json.loads(self.rfile.read(length) or b"{}")
            try:
                if route == "/api/decision":
                    async def act():
                        snap = next(s for s in await PromptAudit().snapshots() if s.variant == body["variant"])
                        return asdict(_decide(snap, body["key"], body["verdict"], body.get("note", ""), None, "human"))
                elif route == "/api/resolve":
                    async def act():
                        return asdict(await PromptAudit().resolve(body["id"], body.get("note") or "closed in the page"))
                elif route == "/api/accept":
                    async def act():
                        return {"variants": list(await PromptAudit().accept(body.get("note", "")))}
                else:
                    self._ok(b'{"error":"not found"}', status=404)
                    return
                self._ok(json.dumps(server.call(act)).encode())
            except Exception as error:
                self._ok(json.dumps({"error": f"{type(error).__name__}: {error}"}).encode(), status=400)

    return Handler


def _ctx(_env=None) -> dict:
    """Open decisions for the model, only when there are some."""
    try:
        rows = [d for d in _decisions() if not d.resolved]
    except Exception:
        return {}
    if not rows:
        return {}
    return {"prompt_audit": {"open_decisions": len(rows), "read": "prompt_audit.requests()"}}


ext = vis.Extension(
    "prompt-audit",
    description="Show the system prompt part by part, per runtime and role, and keep the audit decisions.",
    alias="prompt_audit",
    prompt=(
        "System prompt question or audit -> `prompt_audit.snapshot()` (parts, owners, tokens) or "
        "`prompt_audit.open()` (page for the person). Changes that the person asks for in the page -> "
        "`prompt_audit.requests()`; apply each in the source of its part, then "
        "`prompt_audit.resolve(id, 'done in <sha>')`."
    ),
    ctx=_ctx,
)
ext.expose(PromptAudit(), name="prompt_audit")
