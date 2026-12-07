# Rationale

I started Vis so an agent could use my tools, follow my team's process, and show how it got a result.

## Tools replace reminders

I can describe which tests to run in a skill or write a Python
function that selects and runs them. I can test and reuse the function. A hook can run it after
every edit. The [code-check hook](extension-design.md#check-code-complexity-after-edits) reports
Python nesting without blocking the edit.

Vis ships without Gerrit or Jenkins integrations. Add them as [extensions](extending.md) and
keep the context and judgment in `AGENTS.md` and skills. You choose the checks and review the result.

## Python connects the steps

The model writes Python that calls tools and engine operations as functions. One model request
can search, inspect results, and pick the next call. Independent calls can run together when their
tools allow it. Calls that need results wait for them.

Vis saves session helpers as source across restarts. In-memory objects are temporary. Vis tells
the model about its session root and permissions, keeps relevant evidence, and summarizes completed
work. It saves the full [history](context-management.md).

If your tools cover the work, turn off Bash. Model code runs in a [sandbox](python-sandbox.md).
Installed extensions run as trusted Python with host access. Install only ones you trust.

## Activities show how the agent reached a result

I needed to see the tests, failures, and evidence without reading raw output. An **Activity**
shows passing and failing test counts or a file diff. Open it for details.

Extensions return structured data to the agent and choose your view.
[The CI example](extension-design.md#show-a-ci-report-without-hiding-failures) shows failures,
empty results, and errors.

## One gateway serves the terminal, the desktop, and the phone

I work in the terminal, open a desktop window, and reply from my phone. All three use the
same gateway sessions on the project computer. [Quickstart](quickstart.md#install)
