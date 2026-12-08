# Reporting a bug

Report bugs at <https://github.com/Blockether/vis/issues>.
For extensions that fail to load, start with [Extension troubleshooting](extension-troubleshooting.md).

## Security issues

Report security issues privately. Email sandbox escapes, credential leaks, unauthenticated gateway access, and other security issues
to <security@blockether.com>. Include the affected version.

## What to include

- `vis-agent --version`, OS, and whether you use `vis-micro` or `vis`.
- `vis-agent doctor` output. Vis redacts credentials. Check paths before sharing.
- Steps, result, and expected result. Reproduce in an empty directory if possible.
- Relevant [configuration](configuration.md) with secrets replaced by `${ENV_VAR}`.
- Error and nearby [log lines](logging.md).

## What to leave out

Public reports stay online and can be found by search. Remove these before posting.

| Remove | Examples or replacement |
|---|---|
| Secrets | API keys, tokens, `state.yml`, `gateway.token`, `devices.json` |
| Session data | `vis.mdb` and raw journals in `~/.vis/gateway/events/` |
| Private work | Code, diffs, and API details. Use a minimal public example. |
| Identifying details | Employer, client, and product names, internal hosts, private URLs, and personal data. Replace home paths such as `/Users/jane/work/acme/…` with `<project>/…`. |

## Sharing a transcript

Export from the [session](sessions.md#export-a-session) or [API](sessions-api.md#export-a-session).

```bash
vis-agent sessions export <SESSION-ID> --md > /tmp/report.md
```

Exports are unredacted. Read the whole file, keep only the relevant turns, and replace project
names, hosts, and paths. Search for `key`, `token`, `secret`, `password`, `https://`, and
your company name. Screenshots and recordings can show real files. Use a scratch project
or crop them to the bug.

## Template

```markdown
**Version:** <vis-agent version, vis-micro or vis, OS version, architecture>

**What I did:** ran `/reload` after adding a Python extension.
**What happened:** the tool disappeared from the session.
**Expected:** the tool is registered again.

**Repro** (empty directory, no project config):
1. mkdir /tmp/repro && cd /tmp/repro
2. mkdir -p .vis/extensions && cp greeter.py .vis/extensions/
3. vis-agent, then /reload

**vis-agent doctor:** <paste>

**Error:** <the relevant lines>
```
