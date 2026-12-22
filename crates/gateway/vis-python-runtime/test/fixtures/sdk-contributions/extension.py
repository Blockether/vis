from pathlib import Path

from blockether.vis import errors, state
from greeter import ext

try:
    state.get("registration_probe")
except errors.NotBound:
    pass
else:
    raise AssertionError("Bind must not have a host service binding.")

ext.prompt = "Use names as strings."
ext.grant(
    Path(__file__).parent / "src" / "greeter.py", reason="Read the greeting source."
)

_saved = {}
_change = None
_printer = None


def read(root):
    return _saved.get(root)


def write(root, value):
    _saved[root] = value


def on_change(old, new, scope):
    global _change
    _change = [old, new, scope]


ext.setting("salutation", read=read, write=write)
ext.setting("preference", on_change=on_change)


@ext.provider("greeting_test")
def token():
    return {"token": "test-token", "api_style": "openai_responses"}


@ext.provider("greeting_test", callback="auth_fn")
async def auth(printer):
    global _printer
    _printer = printer
    printer("Sign in to the test provider.")
    return "ok"


@ext.hook("kickoff")
def kickoff(event):
    return {"llm_headers": {"X-Greeting-Provider": event["provider"]["id"]}}


@ext.automation("greet")
async def automate(event):
    return {
        "change": _change,
        "request": event["request"],
        "root": event["project_root"],
    }


@ext.slash("greet")
def greet_command(event):
    return "Hello, " + event["args"][0] + "!"


@ext.slash("stale-printer")
def stale_printer(_event):
    _printer("This line must not reach the host.")
