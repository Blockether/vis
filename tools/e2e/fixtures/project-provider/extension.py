"""An offline managed provider for the public-route proof."""

from time import sleep

from blockether.vis import Extension
from blockether.vis.providers import ProviderCredential, ProviderLimits, ProviderModel, ProviderPreset, ProviderStatus

extension = Extension()
project_rate = extension.setting("fixture_provider_project_rate")
selected = False
auth_calls = 0


def sign_in(printer):
    global selected, auth_calls
    auth_calls += 1
    printer("Open https://sign-in.fixture.invalid/device in your browser.")
    sleep(0.65)
    selected = True
    return "ok"


def sign_out():
    global selected
    selected = False


def instructions():
    return ["Sign in to the test provider."]


def status():
    return ProviderStatus(is_authenticated=selected)


def limits():
    return ProviderLimits(rpm=(11 if project_rate.get() else 10) + auth_calls, tpm=250)


def models(provider, router_opts):
    return [ProviderModel(name="scoped-model", context=8192, is_tool_calls_supported=True)]


@extension.provider(
    "fixture-provider", "Project Fixture", is_managed=True,
    preset=ProviderPreset(base_url="__LOOPBACK__", api_style="openai", default_models=["scoped-model"]),
    status_fn=status, auth_fn=sign_in, auth_prompt_fn=instructions, logout_fn=sign_out,
    limits_fn=limits, enrich_models_fn=models,
)
def token():
    return ProviderCredential("neutral-local-token") if selected else None
