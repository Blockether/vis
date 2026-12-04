"""The operations that a Vis worker door supplies."""

from __future__ import annotations

from collections.abc import Callable, Mapping, Sequence
from typing import Any, Protocol, TypeVar, runtime_checkable

_SettingValue = TypeVar("_SettingValue", bool, str)


@runtime_checkable
class Host(Protocol):
    """Operations every injected or outside `vis` host must implement."""

    def contract_problems(
        self, name: str, definition: str | None, value: str
    ) -> list[str]:
        """Check a JSON frame against a shared contract."""
        ...

    def workspace_root(self) -> str:
        """Read the active session working copy, or the outside process directory."""
        ...

    def project_root(self) -> str:
        """Read this extension's project in the session working copy, or the outside process directory."""
        ...

    def python_environment(self) -> str:
        """Read the project's `python.environment`: `project` or `shared`."""
        ...

    def python_dependency_sync(self) -> str:
        """Read the project's `python.dependency_sync`: `auto` or `never`."""
        ...

    def python_runtime(self) -> Mapping[str, Any]:
        """Read where this Vis keeps its Python: launcher, executables and shared packages."""
        ...

    def workspace_files(self) -> list[str] | None:
        """List the files that Git sees in the working copy, or None without Git."""
        ...

    def setting_declarations(
        self, specs: Sequence[Mapping[str, Any]]
    ) -> list[dict[str, Any]]:
        """Validate the declarations and fill defaults from the contract schema."""
        ...

    def setting(self, id: str, default: _SettingValue) -> _SettingValue:
        """Read one setting from the current callback snapshot, as the type of `default`."""
        ...

    def setting_root(self) -> str:
        """The project directory that `read` and `write` of a setting receive."""
        ...

    def state_get(self, key: str) -> Any:
        """Read one value out of the extension's durable state."""
        ...

    def state_put(self, key: str, value: Any) -> None:
        """Write one JSON value into the extension's durable state."""
        ...

    def state_del(self, key: str) -> None:
        """Drop one key from the extension's durable state."""
        ...

    def state_keys(self) -> list[str]:
        """List every key the extension's durable state holds."""
        ...

    def log(self, level: str, message: str) -> None:
        """Emit one engine log line at a level."""
        ...

    def notify(
        self,
        text: str,
        level: str,
        title: str | None,
        duration_ms: int | None,
        notice_id: str | None,
        scope: str | None,
    ) -> None:
        """Show one toast in the session, or in every open session for a global scope."""
        ...

    def bus_publish(self, topic: str, data_json: str, scope: str) -> int:
        """Give one signal to the subscribers that get it. Return their count."""
        ...

    def bus_subscribe(
        self, pattern: str, listener: Callable[[Any], Any], scope: str | None
    ) -> str:
        """Call `listener` with each later signal of `pattern`. Return the subscription ID.

        A signal is a dict of `topic`, `data_json` (the JSON text of the publisher),
        `scope` and `published_at_ms`.
        """
        ...

    def bus_unsubscribe(self, subscription_id: str) -> bool:
        """End one subscription of this extension. Return True when it was open."""
        ...

    def request(self, frame: str) -> str:
        """Send one SDK request frame as JSON. Return the reply envelope as JSON."""
        ...

    def bound_session(self) -> str | None:
        """Return the ID of the bound Vis session, or None."""
        ...

    def shell(self, options: Mapping[str, Any]) -> Mapping[str, Any]:
        """Start one shell Task, or attach to a live alias."""
        ...

    def jailed_shell(self, options: Mapping[str, Any]) -> Mapping[str, Any]:
        """Run one shell operation inside the workspace jail."""
        ...

    def shell_task(
        self, token: Any, op: str, options: Mapping[str, Any]
    ) -> Mapping[str, Any] | list[Mapping[str, Any]] | bool:
        """Read, cancel, or send to the shell Task that this capability names."""
        ...

    def call_env(self) -> Mapping[str, str | None]:
        """Read the variables that `before` op hooks added to the current tool call."""
        ...

    def is_detached(self) -> bool:
        """True when the current tool let its caller continue without it."""
        ...

    def tool_call_provider(self) -> str | None:
        """Return the provider that served the model tool call that runs now, or None."""
        ...

    def request_input(
        self,
        request_json: str,
        validator_arities_json: str,
        run_validator: Callable[[str, int, str, str], str],
    ) -> str:
        """Ask the human, and block until the answer settles or is cancelled."""
        ...

    def live(self, envelope_json: str, listener: Any = None) -> str:
        """Open, patch, read or close a live view.

        On `open`, `listener(event)` gets each human event of a panel view.

        `state` accepts timeout_ms (0..86400000) and after_seq (nonnegative).
        A positive timeout blocks until the sequence differs or the view closes.
        An unchanged timeout returns is_open=True, timed_out=True, without view.
        Ordinary state reads and changed waits return the current view with seq.
        """
        ...

    def activity(self, presentation: dict[str, Any]) -> bool:
        """Replace the running symbol's headline, summary, content and sections."""
        ...

    def reveal_secret(self, handle: str) -> str | None:
        """Resolve a `vis-secret:` handle to its plaintext."""
        ...

    def forget_secret(self, handle: str) -> bool:
        """Drop the plaintext a secret handle stands for."""
        ...

    def declare_env(self, declarations_json: str) -> str:
        """Resolve the environment variables the extension declared."""
        ...

    def call_tool(
        self, tool: str, args: Sequence[Any], kwargs: Mapping[str, Any]
    ) -> Any:
        """Run one active session tool by the name `py3` calls."""
        ...

    def read_session(self, target: Mapping[str, Any]) -> Mapping[str, Any]:
        """Read one session view as the sandbox `read_session` does."""
        ...

    def attach(self, options: Mapping[str, Any]) -> str:
        """Store one artifact of the running block. Return its descriptor as JSON."""
        ...

    def attach_reference(self, options: Mapping[str, Any]) -> str:
        """Keep a reference to a file above the limit. Return its descriptor as JSON."""
        ...

    def attachment_limit(self) -> int | None:
        """Return the most bytes that one stored artifact can have, or None."""
        ...

    def list_attachments(self) -> str:
        """List the session's artifact descriptors as JSON, pending ones included."""
        ...

    def get_attachment(self, target: str, version: int | None) -> str:
        """Return the descriptor of one artifact as JSON."""
        ...

    def read_attachment(self, target: str, version: int | None) -> str:
        """Return the bytes of one artifact as base64 text."""
        ...

    def show_attachment(self, target: str, version: int | None) -> Sequence[str | int]:
        """Queue a stored image for the next model request: id, filename, type, size."""
        ...
