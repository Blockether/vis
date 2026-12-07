# Rationale

I started Vis because I needed a coding agent that could do more than read source code. It had
to use my tools, follow my team's process, and show how it reached a result. I also wanted to
follow the same work from my terminal, desktop, and phone.

## Tools replace reminders

I kept adding rules to skills. Remember this check. Use that command. Models got better at
ordinary coding, but I still had to explain how my team worked. A better model does not know why
your team uses Gerrit instead of GitHub or Jenkins instead of GitHub Actions.

You know which tests apply and what makes a change safe to review. Suppose each change needs a
particular set of tests. You can describe the rules in a skill, or write a function that selects
and runs the tests. You can test and reuse the function. If a check must run after every edit,
use a hook so the model does not have to ask.

A Vis extension gives the agent those operations as Python functions. Gerrit and Jenkins are
integrations you can build, not tools Vis includes. Start with one repeated task and give the
function clear inputs and useful results. Keep `AGENTS.md` and skills for context, explanations,
and work that needs judgment.

Extensions make the repeated steps predictable, not the model. You still choose the checks and
review the result. For example, the [code-check hook](extension-design.md#check-code-complexity-after-edits)
measures Python nesting after each edit and reports what it finds. It does not undo the edit.

## Python connects the steps

Models already write Python to work with code and data. A small operation does not need its own
model request or a node in a workflow graph. In my own work, Astra 6 uses Python well to run tasks.

Vis exposes both tools and engine operations as Python functions. In one program, the model can
search, inspect results, and choose what to call next. Independent operations can run at the same time if their tools support concurrent calls. An operation that needs a result waits for it. The model still calls tools in a
loop, but you can write a repeated procedure as code that you can read and test.

Vis saves the source of the session's helpers, not their objects in memory. The model can reuse
the helpers when you return to the session, even after a restart. Vis also tells the model about
its session root, permissions, and available context. As the conversation grows, the agent keeps
relevant evidence and summarizes completed work. Vis still stores the full history.

If your tools cover a workflow, you can turn off Bash so the agent uses those tools instead.
That gives you more control over what it can do. The model's Python runs in a
[sandbox](python-sandbox.md). Installed extensions run as trusted Python with host access.
Install only extensions you trust.

## Activities show how the agent reached a result

A stream of shell output was enough for my experiments at home. At work, I needed to see what the
agent checked, what failed, and what supported its answer. Raw output took too long to sort through.

Vis shows a test run as an **Activity** with pass and fail counts. A file change shows its diff.
Open the details when you need them, without having to reconstruct the work from the final summary.

Your extension chooses how its work appears. The agent gets structured data for its next step.
You get a view that fits the task. For example, a CI report that loads without error must still
show failed tests. The [Activity example](extension-design.md#show-a-ci-report-without-hiding-failures)
shows failures, empty results, and errors.

## One gateway serves the terminal, the desktop, and the phone

I develop in the terminal and use the desktop app when I want a separate window. On my phone,
I can check progress or reply without going back to my desk.

All three apps connect to the gateway that runs your sessions. Work stays on that computer.
Switching devices opens the same session without copying the conversation or starting a second
agent. To connect an app, follow the [Quickstart](quickstart.md#install).

## See also

- To install Vis, connect an app, and try a task, read [Quickstart](quickstart.md).
- To turn repeated work into a tool, read [Extending Vis](extending.md).
- To see working checks and Activities, read [Extension design](extension-design.md).
- To learn what a long session keeps, read [Context management](context-management.md).
