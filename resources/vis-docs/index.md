Vis is an agent harness that connects a model to tools in your project. Those tools can read files, edit code, and run commands and checks.

**Activities** show each step as a view. A database query shows as formatted SQL, and its result shows as a table.
[Give your tool a view](extension-design.md#show-a-ci-report-without-hiding-failures).

Vis reuses helpers in a Python runtime that stays alive for the session.
[Sandbox state after a restart](python-sandbox.md#sandbox-state-after-a-restart)

Vis gives the model a [CPython interpreter](python-sandbox.md). In each step, the model writes a
short Python program that calls tools as functions and uses their results. It finds extension
functions with `apropos`.
The [process jail](jail.md) is off by default. With it on, commands use Seatbelt on macOS
or bubblewrap on Linux.

The terminal, desktop, and phone apps show the same sessions.

## How Vis runs a task

Search and run tests in one step.

```python
hits = grep({"query": ["def parse_date"], "paths": ["src"]})
print(hits)
tests = await bash("pytest tests/test_dates.py -q", wait=60)
print(tests.exit, tests.logs(-10).out)
```

Only printed text goes back to the model. [Full tool results](python-sandbox.md#reading-tool-results)
stay in Python variables.

[![In each step, the model writes one Python program. The program calls Vis tools and extension functions, and its printed results start the next step. Saved sessions and helpers become an extension, and the model finds its functions with apropos.](assets/diagrams/execution-model.svg)](assets/diagrams/execution-model.svg)

Vis saves sessions and helpers. With [`toggles.introspection: true`](configuration.md#feature-toggles),
the model can read past sessions:

> Read my last three release sessions. Write a helper that runs their checks in the same order.
> Then make it an extension with tests.

The model calls the [extension](extending.md) as one function. It runs the same steps each time.

## Improve Vis for your project

Build tools, run real tasks, measure results, and fix failures. Run the same tasks again.

[![Build tools for your project, run real tasks, measure the results, and inspect the failures. Then improve the tools and the checks, and run the same tasks again.](assets/diagrams/improvement-loop.svg)](assets/diagrams/improvement-loop.svg)

- [Tested Python tools](extending.md) handle repeated work.
- [Live views](live-views.md) show progress, tables, logs, and controls while the agent waits.
  Forms and views share [components](components.md).

[`vis-agent python --shared`](python-sandbox.md#run-programs-with-vis-agent-python) runs your
script with the agent's CPython and packages. Bind a client and session before calling `tools`.

- [Extensions call `tools`](extension-api.md#call-other-session-tools) in the calling session.
- The [Python SDK](python-sdk.md) runs code via [`post_session_run`](sessions-api.md#operations)
  with all session tools and no model.

## Start using Vis

[Quickstart](quickstart.md)

- [Continue, stop, fork, or find your work](sessions.md) in saved sessions.
- [Choose a provider and a model](configuration.md#providers-and-models), or use a local model.
- [Connect the desktop app or a phone](quickstart.md#connect-an-app).
- [Connect with Tailscale](gateway-service.md#access-from-anywhere-with-tailscale). Vis finds its address automatically.
- [Ask another session for help](council.md) or for a second review.
- [Learn how Vis keeps a long conversation usable](context-management.md).
- [Read why Vis works this way](rationale.md).

## Customize Vis

- [Choose providers, models, and project settings](configuration.md).
- [Tell Vis how your codebase works](project-instructions.md).
- [Give Vis reusable instructions for a task](skills.md).
- [Add an extension or share your own](extension-packages.md).
- [Give the web app your own name, logo, and theme](white-label.md).

## Automate or embed Vis

- [Run a prompt on a schedule or from a webhook](automations.md).
- [Run Vis from a Python program](python-sdk.md).
- [Build a client in any language](#build-in-any-language) from the OpenAPI document.
- [Build a tool that Vis can call](extending.md) in an extension.

## Build in any language

The [OpenAPI 3.1 document](/openapi.json) lists built-in routes, requests, responses, and errors.
Use it to generate a typed client or build an extension or engine in any language.

Each gateway serves a copy for its version at `GET /openapi.json` without a token.
Vis maintains the [Python SDK](python-sdk.md).

## Run Vis for a team

One gateway can serve several people and devices.

- [Compare installation methods and update Vis](distributions.md).
- [Run a gateway as a shared service](gateway-service.md).

## Compare Vis with other agents

Based on agent documentation from 20 November 2026.

| Feature | Vis | [Claude Code](https://code.claude.com/docs) | [Codex](https://developers.openai.com/codex) | [OpenCode](https://opencode.ai/docs) | [pi](https://pi.dev) |
| --- | --- | --- | --- | --- | --- |
| License | Apache-2.0 | Proprietary | Apache-2.0 | MIT | MIT |
| Models | [Many providers and local models](configuration.md#providers-and-models) | Claude models | OpenAI models, and other providers that you configure | Many providers and local models | Many providers and local models |
| Apps | Terminal, desktop, web, iOS, and Android | Terminal, IDE, desktop, web, iOS, and Android | Terminal, IDE, desktop, web, and phone | Terminal, beta desktop app, web, and phone | Terminal |
| How the model uses tools | [A Python program in each step](rationale.md#python-connects-the-steps). Extensions add Python functions, which the model finds with `apropos` [when it needs them](context-management.md#discovery-instead-of-catalogs). | Tool calls | Tool calls | Tool calls | Tool calls, and an optional JavaScript `codemode` tool |
| Extensions | [Python packages](extension-packages.md) | Plugins with skills, hooks, subagents, and MCP servers | Skills and MCP servers | JavaScript and TypeScript plugins | TypeScript extensions and packages |
| Subagents | [Yes](council.md) | Yes | Yes | Yes | No, a package can add them |
| Use from your own code | [Python SDK](python-sdk.md) and an [OpenAPI document](#build-in-any-language) | Agent SDK for Python and TypeScript | Codex SDK and app server | JavaScript SDK and HTTP server | TypeScript SDK and RPC |

## Gallery

<section class="screenshot-gallery" id="screenshot-gallery" data-screenshot-gallery role="region" aria-roledescription="carousel" aria-label="Vis screenshots">
  <div class="screenshot-gallery__track" id="screenshot-slides" tabindex="0" aria-label="Vis screenshots; use Left and Right arrow keys to browse">

  <figure class="screenshot-gallery__slide" id="desktop-gallery" role="group" aria-roledescription="slide" aria-label="1 of 9">
    <a class="screenshot-gallery__image" href="assets/screenshots/desktop-conversation.png" aria-label="Open full-size screenshot: Desktop · Conversation">
      <img src="assets/screenshots/desktop-conversation.png" alt="Desktop Vis with the fieldnotes project sidebar and the tag search fix, with its patch and test run open." width="1280" height="800" loading="lazy" decoding="async">
    </a>
    <figcaption>Desktop · Conversation</figcaption>
  </figure>

  <figure class="screenshot-gallery__slide" id="ios-gallery" role="group" aria-roledescription="slide" aria-label="2 of 9">
    <a class="screenshot-gallery__image" href="assets/screenshots/ios-conversation.png" aria-label="Open full-size screenshot: iOS · Conversation">
      <img src="assets/screenshots/ios-conversation.png" alt="Vis on iOS showing the end of the tag search fix: regression tests, other checks and work not done." width="1206" height="2622" loading="lazy" decoding="async">
    </a>
    <figcaption>iOS · Conversation</figcaption>
  </figure>

  <figure class="screenshot-gallery__slide" id="tui-gallery" role="group" aria-roledescription="slide" aria-label="3 of 9">
    <a class="screenshot-gallery__image" href="assets/screenshots/tui-conversation.png" aria-label="Open full-size screenshot: TUI · Conversation">
      <img src="assets/screenshots/tui-conversation.png" alt="Vis TUI with the Projects sidebar open next to the finished tag search fix in the fieldnotes project." width="1255" height="756" loading="lazy" decoding="async">
    </a>
    <figcaption>TUI · Conversation</figcaption>
  </figure>

  <figure class="screenshot-gallery__slide" role="group" aria-roledescription="slide" aria-label="4 of 9">
    <a class="screenshot-gallery__image" href="assets/screenshots/desktop-release.png" aria-label="Open full-size screenshot: Desktop · Release">
      <img src="assets/screenshots/desktop-release.png" alt="Desktop Vis showing a release 0.3.0 preparation task with its version bump, changelog and checks." width="1280" height="800" loading="lazy" decoding="async">
    </a>
    <figcaption>Desktop · Release</figcaption>
  </figure>

  <figure class="screenshot-gallery__slide" role="group" aria-roledescription="slide" aria-label="5 of 9">
    <a class="screenshot-gallery__image" href="assets/screenshots/ios-project.png" aria-label="Open full-size screenshot: iOS · Project tour">
      <img src="assets/screenshots/ios-project.png" alt="Vis on iOS showing a tour of the fieldnotes project and the problems that the agent noticed." width="1206" height="2622" loading="lazy" decoding="async">
    </a>
    <figcaption>iOS · Project tour</figcaption>
  </figure>

  <figure class="screenshot-gallery__slide" role="group" aria-roledescription="slide" aria-label="6 of 9">
    <a class="screenshot-gallery__image" href="assets/screenshots/tui-sessions.png" aria-label="Open full-size screenshot: TUI · Session navigator">
      <img src="assets/screenshots/tui-sessions.png" alt="Vis TUI session navigator with the three fieldnotes sessions and a preview of the tag search fix." width="1255" height="756" loading="lazy" decoding="async">
    </a>
    <figcaption>TUI · Session navigator</figcaption>
  </figure>

  <figure class="screenshot-gallery__slide" role="group" aria-roledescription="slide" aria-label="7 of 9">
    <a class="screenshot-gallery__image" href="assets/screenshots/desktop-settings.png" aria-label="Open full-size screenshot: Desktop · Settings">
      <img src="assets/screenshots/desktop-settings.png" alt="Desktop Vis settings with the paired machine, settings groups and application toggles." width="1280" height="800" loading="lazy" decoding="async">
    </a>
    <figcaption>Desktop · Settings</figcaption>
  </figure>

  <figure class="screenshot-gallery__slide" role="group" aria-roledescription="slide" aria-label="8 of 9">
    <a class="screenshot-gallery__image" href="assets/screenshots/ios-sessions.png" aria-label="Open full-size screenshot: iOS · Sessions">
      <img src="assets/screenshots/ios-sessions.png" alt="Vis on iOS listing the three sessions of the fieldnotes project on one paired machine." width="1206" height="2622" loading="lazy" decoding="async">
    </a>
    <figcaption>iOS · Sessions</figcaption>
  </figure>

  <figure class="screenshot-gallery__slide" role="group" aria-roledescription="slide" aria-label="9 of 9">
    <a class="screenshot-gallery__image" href="assets/screenshots/tui-settings.png" aria-label="Open full-size screenshot: TUI · Settings">
      <img src="assets/screenshots/tui-settings.png" alt="Vis TUI settings with general and view options and the configured model providers." width="1255" height="756" loading="lazy" decoding="async">
    </a>
    <figcaption>TUI · Settings</figcaption>
  </figure>

  </div>

  <div class="screenshot-gallery__controls" hidden>
    <button type="button" data-previous aria-controls="screenshot-slides" aria-label="Previous screenshot">← Previous</button>
    <span role="status" aria-live="polite" aria-atomic="true">1 / 9</span>
    <button type="button" data-next aria-controls="screenshot-slides" aria-label="Next screenshot">Next →</button>
  </div>
</section>
