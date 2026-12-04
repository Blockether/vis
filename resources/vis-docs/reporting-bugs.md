# Reporting a bug

Vis tracks bugs at <https://github.com/Blockether/vis/issues>. A public report should contain
only what someone needs to reproduce the bug. Check transcripts for private code and credentials
before you share them.

## When to use

- **Vis crashed, stopped responding, or gave a wrong result, and you can make it happen again.**
  Collect [what to include](#what-to-include) and fill in the [template](#template).
- **You found a security problem, such as a sandbox escape or a credential leak.** Do not open a
  public issue. Follow [Security issues](#security-issues).
- **The report needs a transcript or logs.** Remove private code and credentials first. See
  [What to leave out](#what-to-leave-out) and [Sharing a transcript](#sharing-a-transcript).

If your own extension does not load, start with
[Extension troubleshooting](extension-troubleshooting.md).

## Security issues

Email <security@blockether.com> with the affected version. Do not open a public issue for a
sandbox escape, a credential leak, unauthenticated gateway access, or any other vulnerability.

## What to include

Fill in the [issue template](#template) with these details:

- The output of `vis-agent --version`, your OS, and whether you run the native or JVM build.
- The output of `vis-agent doctor`. Vis redacts credentials, but check the paths before you share it.
- What you did, what happened, and what you expected.
- A minimal reproduction in an empty directory if possible.
- The relevant configuration with each secret replaced by `${ENV_VAR}`.
- The error and nearby lines, not the entire log. See [Logs and diagnostics](logging.md) for paths and retention.

## What to leave out

- API keys and tokens.
- Configuration that holds credentials, such as `state.yml`, `gateway.token`, `devices.json`, and `devices.edn`.
- Session databases such as `vis.mdb`, and the raw event journals in `~/.vis/gateway/events/`.
- Private source code, diffs, and API details. Use a minimal public example.
- Employer names, client names, product names, internal hostnames, and private URLs.
- Personal data. A public issue is permanent, and search engines index it.
- Home paths such as `/Users/jane/work/acme/…`. Write `<project>/…`.

## Sharing a transcript

If you cannot show the bug without a transcript, export it:

```bash
vis-agent sessions export <SESSION-ID> --md > /tmp/report.md
```

Vis does not redact exports. Before you share the file:

1. Read the entire file.
2. Keep only the turns that show the bug.
3. Replace project names, hosts, and paths.
4. Search for `key`, `token`, `secret`, `password`, `https://`, and your company name.

Screenshots and recordings show your real files. Use a scratch project, or crop the image to show
only the bug.

## Template

```markdown
**Version:** <vis-agent version, native or JVM, OS version, architecture>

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

## See also

- To create a transcript export, read [Sessions](sessions.md#export-a-session).
- To export a transcript from a script, read [Sessions API](sessions-api.md#export-a-session).
- To find the settings that you report, read [Configuration](configuration.md).
