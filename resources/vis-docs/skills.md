# Skills

A skill is a folder with a `SKILL.md` file that tells Vis how to do a task, such as a review or a
release. Keep any scripts and templates for the task in the same folder. Vis lists the name and
description in its prompt and reads the full instructions when it needs them.

Skills for Claude Code, pi, OpenCode, or the [agent skills standard](https://agentskills.io) work
without changes.

## When to use

- **You explain the same workflow to Vis for every release, review, or migration.**
  [Write it once as a skill](#write-a-skill).
- **The procedure is too long for `AGENTS.md`.** Vis includes `AGENTS.md` in every turn. For a
  skill, Vis lists only the name and the description until a task needs the full instructions.
- **You already use skills with Claude Code, pi, or opencode.** Vis searches
  [the same folders](#where-vis-looks).
- **You want Vis to follow a particular skill now.** Name it with
  [`/skill:<name>`](#use-a-skill-explicitly).
- **A skill must not be offered for this task or project.**
  [Switch it off](#control-availability). The skill files stay.

Put rules that apply to every task in
[`AGENTS.md`](project-instructions.md#project-rules-agents-md). When the task needs a tool that Vis
can call, write an [extension](extending.md).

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

Vis reads `name` and `description` from the `SKILL.md` frontmatter. In `description`, tell the
model when to choose the skill. If you omit `name`, Vis uses the folder name.

## Where Vis looks

Vis searches in this order and uses the first skill with a given name.

| Location | Scope |
|---|---|
| `.vis/skills` | Project |
| `.claude/skills` | Project |
| `.pi/skills` | Project |
| `.agents/skills` | Project |
| `.opencode/skills`, then `.opencode/skill` | Project |
| Nested projects using those same locations | When the session is at the Git root |
| `~/.claude/skills` | User |
| `~/.claude/plugins/cache/**/skills` | Installed Claude Code plugins |
| `~/.pi/agent/skills` | User |
| `~/.agents/skills` | User |
| `~/.config/opencode/skills`, then `~/.config/opencode/skill` | User |
| Registered extension packages | Qualified `package/skill` names |

Vis also searches each parent directory's project locations up to the Git root. At the Git root, Vis
skips nested projects that Git ignores. It also skips projects under dependency directories such as
`.venv`, `venv`, `site-packages`, and `node_modules`.

Vis picks up local changes without a restart. To update a bundled skill, run `/reload`. If the
reload fails, Vis keeps the last version that worked. A local skill with the same qualified name
overrides a package skill without changing the package's tools.

To ship instructions and resources with an extension, see
[bundled skills](extension-packages.md#bundled-skills). Package installation and `doc(name)` do not
run a skill or grant permission for its actions.

## Use a skill explicitly

If you do not name a skill, the model chooses when to use one. To choose it yourself, enter
`/skill:<name>` and an optional task:

```text
/skill:release-checklist
/skill:release-checklist for the 2.1 branch
```

The `/` list shows skills only when you search by name.

## Control availability

1. Open global, project, group, or session settings.
2. Under **Skills**, switch off the skill.

Vis no longer lists the skill or includes it in the prompt. `doc()` no longer returns the skill, and
Vis does not expand its slash command.

To restore the parent setting, choose **Use inherited value**. The global switch applies to sessions
without a more specific override. For details, see
[scoped settings](configuration.md#project-group-and-session-settings).

Bundled skills follow the extension's Auto, On, or Off setting. To remove a bundled skill from use,
switch the extension off.

A switch cannot remove instructions already in the conversation or restrict file access. To restrict
access, use the [process jail](jail.md).

## See also

- To set rules or save a prompt, read [Project instructions](project-instructions.md).
- To give Vis a tool instead of instructions, read [Extending Vis](extending.md).
