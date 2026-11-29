"""Synchronous agent, session, client and Council APIs.

For installation, workflows and lifecycle choices, use the
[Python SDK guide](https://vis.blockether.com/python-sdk.html).
"""

from ._agent import Agent, AgentExtensions, StructuredOutputError, final_answer
from ._agents import Subagent, SubagentRecord, SubagentTask
from ._client import (
    AgentName,
    Apps,
    Attachment,
    Brand,
    EngineClient,
    Event,
    Events,
    GatewayClient,
    GatewayError,
    Groups,
    JobEvent,
    JobEvents,
    JSONValue,
    MachineName,
    Models,
    ProtocolError,
    Response,
    Session,
    SessionAttachments,
    SessionGroupChoice,
    SessionKeybindings,
    SessionModelChoice,
    SessionOptions,
    Sessions,
    SessionSpeech,
    SessionViews,
    TransportError,
    Turn,
    VisTimeout,
)
from ._council import (
    Council,
    CouncilEntry,
    CouncilMember,
    CouncilPage,
    CouncilReply,
    CouncilSource,
    CouncilThread,
)
from ._groups import SessionGroup
from ._install import InstallError, ensure_installed, install
from ._local import StdioEngineClient
from ._models import Model, SessionModel
from ._proxy import GatewayProxy
from ._routes import Query, Routes
from ._service import HttpLocalEngineClient
from ._sounds import SoundPreset, Sounds, SoundSettings
from ._speech import Speech, SpeechAudio, Transcript, Voice

__all__ = [
    "Agent",
    "AgentExtensions",
    "AgentName",
    "Apps",
    "Attachment",
    "Brand",
    "Council",
    "CouncilEntry",
    "CouncilMember",
    "CouncilPage",
    "CouncilReply",
    "CouncilSource",
    "CouncilThread",
    "EngineClient",
    "Event",
    "Events",
    "GatewayClient",
    "GatewayError",
    "GatewayProxy",
    "Groups",
    "HttpLocalEngineClient",
    "InstallError",
    "JSONValue",
    "JobEvent",
    "JobEvents",
    "MachineName",
    "Model",
    "Models",
    "ProtocolError",
    "Query",
    "Response",
    "Routes",
    "Session",
    "SessionAttachments",
    "SessionGroup",
    "SessionGroupChoice",
    "SessionKeybindings",
    "SessionModel",
    "SessionModelChoice",
    "SessionOptions",
    "SessionSpeech",
    "SessionViews",
    "Sessions",
    "SoundPreset",
    "SoundSettings",
    "Sounds",
    "Speech",
    "SpeechAudio",
    "StdioEngineClient",
    "StructuredOutputError",
    "Subagent",
    "SubagentRecord",
    "SubagentTask",
    "Transcript",
    "TransportError",
    "Turn",
    "VisTimeout",
    "Voice",
    "ensure_installed",
    "final_answer",
    "install",
]
