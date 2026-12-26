# Skills

A skill is a folder with a `SKILL.md` file for a task like a review or release.
Vis finds it by its name and description with `apropos` and reads the full skill with `doc` when needed.
The prompt does not list the skills, so write a description with the words of the task.
Claude Code, pi, OpenCode, and [standard agent skills](https://agentskills.io) work as they are.

Use [`AGENTS.md`](project-instructions.md#project-rules-agents-md) for rules Vis needs every
turn and [extensions](extending.md) for callable tools.

## Write a skill

```text
.vis/skills/release-checklist/
├── SKILL.md
└── scripts/
    └── verify.sh
```

```markdown
---
name: release-checklist
description: Use when the user requests a release. Verifies, tags and publishes.
---

# Release checklist

1. Run `scripts/verify.sh`.
2. Update the version in `VERSION`.
3. Tag and push.
```

Keep scripts and templates alongside `SKILL.md`. Its frontmatter sets `name` and `description`.
Say when to use it in `description`. The folder name is the default `name`.

## Where Vis looks

The first skill with a given name wins.

| Location, in order | Scope |
|---|---|
| `.vis/skills` | Project |
| `.claude/skills` | Project |
| `.pi/skills` | Project |
| `.agents/skills` | Project |
| `.opencode/skills`, then `.opencode/skill` | Project |
| Same locations in nested projects | When the session is at the Git root. Skips Git-ignored projects. |
| `~/.claude/skills` | User |
| `~/.claude/plugins/cache/**/skills` | Installed Claude Code plugins |
| `~/.pi/agent/skills` | User |
| `~/.agents/skills` | User |
| `~/.config/opencode/skills`, then `~/.config/opencode/skill` | User |
| Registered extension packages | Qualified `package/skill` names |

Vis also searches parent project locations up to the Git root. It skips projects under
dependency folders such as `.venv`, `venv`, `site-packages`, `node_modules` and `target`.
Vis finds nested projects in the background, so their skills can come into the prompt a
few seconds after a new session or a new project folder.

| Change | Effect |
|---|---|
| Local edits | Picked up without a restart. |
| `/reload` | Updates [bundled skills](extension-packages.md#bundled-skills). On failure, keeps the last working version. |
| Same qualified name | Local skill wins. Package tools stay available. |
| Install a package or call `doc(name)` | Leaves the skill idle and grants no permissions. |

## Use a skill explicitly

The model chooses skills unless you enter `/skill:<name>` with an optional task.
The `/` list shows skills when you search by name.

```text
/skill:release-checklist
/skill:release-checklist for the 2.1 branch
```

## Control availability

Under **Skills** in global, project, or session settings, switch off a skill to hide
it from lists, prompts, and `doc()` and stop its slash command from expanding.

| Setting | Effect |
|---|---|
| **Use inherited value** | Restores the parent setting. Global applies without a more specific [override](configuration.md#project-and-session-settings). |
| Bundled skill | Follows the extension's Auto, On, or Off setting. Switch off the extension to disable it. |

Existing conversation text stays. Use the [process jail](jail.md) to limit file access.
