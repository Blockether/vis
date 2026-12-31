# Sessions

Vis saves each conversation as a session you can reopen or fork. To manage sessions from code, use the [Sessions API](sessions-api.md).

## When to use

- [Send a correction](#send-a-queued-message-now) during a turn.
- [Find a saved conversation](#find-a-saved-session).
- [Copy a conversation](#fork-a-session) to try another approach.

## Use hands-free voice

Hands-free voice listens while answers play. Vis answers aloud, so it needs a voice.

The gateway finds speech in the microphone stream and submits a complete utterance after 1,100 milliseconds of silence. Partial transcripts never start work. Spoken follow-ups reach the running voice task at its next step. Other requests use the normal queue.

### Start a conversation

Use Companion in a desktop browser with local GigaAM streaming ASR on the gateway. For spoken answers, add Pokka or a provider engine. If the gateway has no voice, the first start downloads Pokka and shows the progress. The microphone opens when the voice is ready. Each gateway supports one live voice session.

1. Open a session and choose **Start hands-free voice**.
2. Allow microphone access if the browser asks. Voice starts without a second press. Speak when you see **Listening**.
3. The microphone stays on across sessions until you mute or end voice.

The browser must report echo cancellation on. Capture stops if it reports off or unknown. The check cannot measure sound quality.

Use dictation or text when speech is unavailable. Hands-free voice uses the transcription and speech engines
chosen in Companion. A [provider engine](speech.md#provider-engines) sends audio to that provider; the FireRedVAD detector still runs locally.

### Test voice on a phone

Native iOS and Android 12 or later support tests. Give consent for each test. Mobile browsers lack this mode.

1. Keep Companion open and lower the speaker volume.
2. Select **Enable mobile audio testing**, then **Start mobile voice test**.
3. Allow microphone access and wait for **Listening**.

iOS uses system voice processing. Android uses its communication audio path and requires active acoustic echo cancellation. Voice stops if cancellation fails to start. The gateway still handles recognition and synthesis.

| Test on each device and audio route | Expected result |
|---|---|
| Play an answer | Speaker echo never starts a request. |
| Speak over an answer | Playback stops and Vis gets your request. |
| Mute the microphone | Capture stops and new answers can still play. The iPhone microphone indicator stays on until you end voice mode. |
| Switch audio route, leave the app, lock the screen, or get an audio interruption | Voice stops. Return and start a new test. |

Muting or unmuting can interrupt speech while the app rebuilds its audio path. Test Bluetooth and speakerphone by hand. Simulators cannot measure physical microphone, speaker, or echo performance. Consent grants a test only.

### Prepare local models

Read the [model and voice terms](#model-and-voice-terms) before downloading. Allow about 1.3 GB on the configured gateway, plus runtime files and project files.

```bash
vis-agent speech models licenses
vis-agent speech models download --gigaam
vis-agent speech models download --pokka    # optional: spoken answers
vis-agent speech models status
```

Live voice requires GigaAM and the native speech runtime. Install them before starting voice. Pokka is optional. The general status command checks neither live readiness nor sound quality.

### Model and voice terms

Keep attribution when redistributing modified weights or clips. Each component has its own terms.

| Component | Terms and source |
|---|---|
| GigaAM ASR weights | MIT. [Pinned model card](https://huggingface.co/ai-sage/GigaAM-Multilingual-v2/blob/c21483b5e185ff32f6fb2e2c801f92f4e7fbfee8/README.md) |
| Pokka | Apache-2.0 weights. It learned from [Kyutai Mimi](https://huggingface.co/kyutai/mimi) (CC-BY-4.0). Its voices are CC0, CC-BY-4.0 or Apache-2.0; `speech models licenses` lists them. No terms to accept. |
| Code | The Vis C engine is MIT, based on tstt by SPE Labs (MIT). Weight and voice terms still apply. |

### Read and hear the answer

Vis speaks the same conversation text it shows. Diagrams, code, links, and documents stay on screen. Ask for a diagram without ending voice mode.

Vis ends with a spoken result or question. Progress is separate. Ask for a silent reply to see the result without speech.

### Control capture, speech and tasks

| Companion control | Effect |
|---|---|
| **Mute microphone** | The green microphone. Stop capture. Speech from before the mute still becomes a request. |
| **Unmute microphone** | Resume capture from the interface. A muted microphone cannot hear an unmute command. |
| **Stop speech** | Takes the place of the microphone while Vis speaks. Stop playback and clear queued audio. The task continues. |
| **Mute speech** | In the **…** menu. Mute output separately from input. |
| **End voice** | Takes the place of the send button. Close voice devices. Tasks continue. |
| **Cancel voice task** | In the **…** menu. Request normal task cancellation. Completed actions stay in place. |
| **Send now** | Pass queued messages to the running task at its next step. |

Say "Stop speaking" or "End voice mode" for the same audio controls. Misheard commands can become requests. Synthetic tests missed some "End voice mode" commands. Use the interface if a command fails.

After a follow-up reaches a task, new replies can speak. Interrupted speech stays skipped. Tasks started outside voice mode can answer in text.

Interruptions leave tool calls and approvals alone. Use the authenticated form for approvals and questions even in voice mode.

### Recover from a voice failure

| If | Do this |
|---|---|
| Speech is unavailable | Check both local models on the gateway. |
| Another voice session is active | End it first. |
| The connection, device, or gateway voice state fails | Use text and check session history before retrying. Tasks can continue after voice stops. [Receipt recovery](sessions-api.md#read-receipts-and-end-the-lease) |
| Capture falls behind and mutes | Unmute when ready. Repeat only requests with a rejection receipt. Unfinished utterances get rejected without starting tasks. Admitted tasks continue. |
| The reply format is invalid | Vis tries one repair without rerunning tools. If it fails, Vis shows and plays a brief notice. Completed work keeps its status. Check visible results before retrying. |

### Privacy and experimental limits

Local recognition and synthesis run on the gateway. A hosted agent can still receive admitted text. Raw PCM is transient. History keeps admitted text, speech metadata, queue counts, processing times, and playback receipts. A receipt estimates playback. It cannot tell what you heard.

Keep the client visible and active. Mobile audio is test-only. Capture stops in the background or on a locked screen. The current text chunk can delay the next spoken answer. After ending voice mode, you can still dictate, replay manually, or type.

| Limit | Detail |
|---|---|
| ASR window and step | 3.467 seconds at first, then 2.933-second steps |
| Latency | No guarantee of a 2-second response or a 200-millisecond interruption. Automated tests cannot establish latency percentiles or acoustic quality. Test echo, simultaneous speech, headsets, and Bluetooth on real devices. |

[Live voice sessions API](sessions-api.md#live-voice-sessions).

## Start a new session

| Where | New session | New session in a Private Space |
|---|---|---|
| Desktop or phone | **New session** | Choose **New session…** in the menu of the space, then a project. |

A new session in a Private Space opens at the top.

## Change the directory of a session

Use `/cd` to see where Bash, file tools, and search start. Pass an existing directory. Relative paths start from the current directory.

```text
/cd ~/projects/api
```

The change takes effect next turn and leaves files in place. A session in a project moves to the new directory's project, or leaves its project if the directory has no project. Its Private Spaces do not change.

## Keep temporary files separate

Vis gives each session a scratch directory under its state directory.

| Where | Scratch path |
|---|---|
| Bash and sandbox Python | `TMPDIR` and `VIS_SESSION_TMPDIR`. With the [jail](jail.md#filesystem-access) on, Bash also gets `TMP` and `TEMP`. |
| Plugin processes | `context.call_env()`. Pass the path as an option if the program ignores `TMPDIR`. |

Move files you want to keep into the project. Run `git worktree remove` on a temporary worktree before cleanup to remove its Git record.

Vis clears scratch after session deletion and managed processes stop, or after 7 days without a turn if nothing claims it. Open environments, managed Bash processes, and managed REPLs hold claims. Untracked detached processes hold none.

## Browser settings and history

Open **Browser** in the right sidebar. Choose **Browser options** (the three dots) → **Browser settings**.
You can also open **Settings** → **Browser**. These choices apply on this device.

- Search with Google (default), DuckDuckGo or Bing. Enter a web address to go straight to the site.
- Set page zoom from 50% to 200% (default 100%). Use **Zoom** in the menu to change just this tab.
- **Save history** keeps up to 100 visits per Space by default. Turning it off leaves past visits in **History**.
- Turn off **Agent control option** to stop sharing and hide **Allow agent control**. Turning it back on requires a new grant.

Choose **Hide composer** to hide the input without losing your draft. Choose **Show composer** to bring it back.
Use **Device toolbar** to fit the page to a phone, tablet or desktop. On the web this changes the viewport only.
In **Find in page**, press Enter for the next match, Shift+Enter for the previous one and Escape to close.
Web pages need the [site script](#share-a-browser-tab-with-the-agent) for Find.

### Save a page or clear browsing data

Use **Browser options** → **Print** or **Take a screenshot**. On Mac, **Downloads** lists up to 100 recent files
and screenshots in `Downloads/Vis Browser`. On the web, Print includes the visible page.
To save a screenshot in a supported desktop browser, select the current Vis tab when prompted.
To let a site download files on the web, choose **Downloads** → **Allow downloads and reload**.

### Desktop Space profiles and AutoFill

Open a second tab in the same Space to keep a site login. On macOS 14 or later, Windows and Linux,
Vis keeps site data on this device across restarts. Tabs share a profile when the gateway address and the set of Spaces match.
A session in two Spaces has its own profile. A session without a Space keeps a separate profile.

**Browser options** → **Clear browsing data** opens in the Browser panel. It starts with history from the
last hour. Choose a time range and the data to remove, then select **Delete data**.
On Mac, clearing cookies and site data or cached files closes pages in the profile.
Deleting cookies can sign you out. On the web, manage site data and logins in the host browser.
To remove imported passwords on desktop, choose **All time**, select **Imported passwords**
and confirm **Remove passwords** in the panel. This leaves the originals in Safari and Chrome.

Choose **Browser options** → **Import from browser** in the Space that should receive the logins.

- **Transfer** appears on macOS 26 or later in builds signed for Apple Credential Exchange.
  Choose **Import**. Within two minutes, start a transfer in a compatible password manager.
  Choose Vis and confirm in Vis. Only password logins with a single HTTPS address qualify.
- **Safari** accepts the ZIP exported by Safari on Mac or a passwords CSV.
- **Chrome** accepts a CSV from **Google Password Manager** → **Settings** → **Export passwords**.

Exports contain readable passwords. Choose a file up to 16 MB. Check the counts and delete the export.
Vis skips existing accounts, incomplete rows and sites without HTTPS. It leaves Safari and Chrome unchanged.
It does not import cookies, passkeys, notes or verification codes.

Vis encrypts the logins locally. The profile key stays in Mac Keychain, Windows Credential Manager
or Linux Secret Service. On Linux, unlock your keyring first. On Mac, **Passwords and autofill**
also opens the system password manager and settings.

Turn off agent control. If you used page tools, choose **Page tools** → **New page** first.
Open the login page and choose **Browser options** → **Passwords and autofill** → **AutoFill login**.
Check the account and site in the system dialog. The scheme, host and port must match the imported site.
Vis fills one visible username and password form that posts to the same site. You submit it.
Choose **New page** before sharing the tab again. Other tabs in the same profile can use a signed-in site.

## Share a Browser tab with the agent

**Browser** lets you and the agent use the same page in the right sidebar.
For example, ask the agent to fill a form, edit a field yourself, then ask it to click **Preview**.

1. As the gateway owner, open **Browser** in an idle session. Only one client can supply tools to the session.
2. Open **Page tools** and choose **Allow agent control**. Wait for **Agent control on**.
3. Ask the agent to open a page or use the current tab. Keep the session in front.
4. Choose **Stop agent control** to disconnect. Closing the sidebar keeps control on. The agent can reopen it.

If you reload Vis or leave the session, choose **Allow agent control** again.
Control covers the Browser tabs in this session. The agent can read visible text, fill fields and click controls.
A click can submit a form. On macOS the agent can also capture the visible page as a PNG up to 2 MiB.
Stop control before showing sensitive information.

The desktop app runs page commands in its webview. In the web app, the site must allow embedding and opt in
to page commands. On a site you maintain, serve a copy of `/vis-browser.js` from the Vis web app.
Load it with `<script src="/vis-browser.js" data-vis-parent="https://vis.example.org"></script>`.
Use the exact origin of your Vis app, including the port if needed.

### Allow JavaScript on one page

Choose **Allow JS** on a trusted page while agent control is on. The agent can run code that reads
and changes data on that page. Choose **Stop JS** to block further scripts. Reloading, navigating,
switching Browser tabs or stopping agent control also clears permission.

On macOS, scripts share the page DOM but run in a separate JavaScript world.
In the web app, the site must also add `data-vis-evaluate` to the script tag above.
The site's content security policy can still block evaluation.

### Inspect the page

Open **Page tools** and choose **Page diagnostics**. You can inspect the page without giving the agent control.
In the web app, diagnostics need the same site script as page commands.

- **Snapshot** shows visible text and the references the agent can use.
- **Console** counts runtime errors and unhandled promises after the page connects. It shows line numbers when available.
- **Network** shows up to 36 recent completed requests. The browser may omit timings, transfer sizes or HTTP status.
  A request can be missing if the page leaves its response unread. An unknown status counts separately
  from a failed request. The list omits URLs, headers and bodies.
- In **Trace**, choose **Record trace**, use the page, then choose **Stop recording** to see a summary.
- **Memory** counts DOM elements and frames. Some engines also report JavaScript heap size.

Choose **Refresh** to read the current values. On desktop, **Page tools** → **Open DevTools**
opens the native inspector for the same tab. Use it to inspect markup or debug JavaScript.
The agent can read error counts and locations without **Allow JS**.

### Browser tools

In a session, use `await apropos("^browser")` to list the tools and `await doc("browser.tabs.open")` for an example.

- `browser.tabs.open(url)` returns a tab with an `id`. Use that ID as `tab`. Use `browser.tabs.list()`,
  `browser.tabs.focus(tab)` and `browser.tabs.close(tab)` to manage tabs.
- `browser.snapshot(tab)` reads up to 100 lines in the viewport. An empty page gets up to 220 ms to render.
  Use `browser.find(tab, text)` for a specific label, even below the fold.
  Pass a reference without brackets to `browser.fill(tab, ref, text)` or `browser.click(tab, ref)`. Read the page again after navigation.
- If you know the label, try `await browser.wait(tab, "button Continue")` without a snapshot first.
  It waits up to 3 seconds for text, ignoring case. It returns the first matching line with a reference when available.
- Page commands require the focused tab. If you switch tabs, the agent must focus the intended tab again.
  Use `browser.navigate(tab, url)`, `browser.back(tab)`, `browser.forward(tab)` or `browser.reload(tab)` to move around.
- `browser.press(tab, key)` and `browser.scroll(tab, direction)` work on the page.
  `browser.screenshot(tab)` captures it on macOS.
- After a snapshot, find or wait, use `browser.evaluate(tab, expression)` with **Allow JS**.
  Read related values together, for example `await browser.evaluate(tab, "[document.title, document.links.length]")`.
  An expression or a block with `return` can use `await`. Send up to 4096 UTF-8 bytes. The result is JSON text
  up to 8192 characters. Vis waits up to 3 seconds for a promise. A timeout does not stop running code.
  Check the page before repeating any action.
- `browser.console(tab)` counts page errors. `browser.heap.snapshot(tab)` reports memory totals when available.
- `browser.network.list(tab)` lists recent requests. Filter by type, plugin or both with
  `browser.network.list(tab, "fetch.json")`. Use `browser.network.get(tab, id)` for timing details.
- Start `browser.trace.start(tab)` before an action. After the action, call `browser.network.wait(tab, "fetch.json")`
  to wait up to 3 seconds for the first matching completion from a request started during this trace.
  Use a fresh trace for each action. Two requests with the same type and plugin can both match.
  WebKit can label a beacon as `other`. Missing timing data does not prove a request failed.
  Call `browser.trace.stop(tab)` even on timeout, then `browser.trace.analyze(tab)` to read the totals.

## Control a running session

### Follow progress

Each progress note has a digest for the steps after it. A row like `1 mutation · 3 observations` counts calls, shows running, failed, and cancelled calls, and gives elapsed time. A stopped step counts as a failure and turns the row red.

| Call | Effect |
|---|---|
| Mutation | Changes something, such as a file. The count shows even at 0. |
| Observation | Reads only. |
| Verification | Checks work, such as with tests. |
| External action | Reaches outside the computer running Vis. |

| To see | Do this |
|---|---|
| Thinking, code, Activity, or the **Interrupted** message | Open the digest. Failures, files, and images also show when closed. |
| A live view | Choose **live** at the end of a closed row, as in `1 mutation · 1 running · live`. It opens the newest running view or, if none runs, the newest recording. |
| Older steps in a large turn | Scroll up in the desktop or phone app. On error, choose **Try again**. |

### Find and cancel a Task

A Task is one operation, such as Bash or a tool call. **Background** lists Tasks in the open session. Calls Vis waits for show after 3 seconds. Other Tasks show at once. Find subagents in the agent team.


| Action | How |
|---|---|
| See running count | Check the chip under the message box, such as **■ 2 background**. |
| Open Background | Select the chip or press **Ctrl+X b b**. Each row gives the command or tool name and elapsed time. |
| Open a live view | Select its app row. |
| Stop one Task | Choose **stop** on its row. The turn continues. |
| Stop all Tasks and running subagents | Choose **stop all** or press **Ctrl+X b s**. Confirm with **Enter** or leave them running with **Esc**. |

**stopping…** stays until the Task ends. Then the row leaves **Background**. Its changes stay. When a subagent's turn ends, Vis stops its Bash processes, REPLs, and Tasks.

### Format a message

The message box shows Markdown while you type. `**now**` becomes a bold word, `- ` starts a list item, and a line with three backticks starts a code block. The marks do not show, but Vis gets the text as you typed it. Your sent message looks the same as an answer.

To turn a heading, list item or quote back into plain text, press **Backspace** at its start. Tables and math show as typed until you send them. A queued message shows as plain words.

### Queue a message

Press **Enter** to start a turn or add the message to the bottom of the queue under progress. The oldest runs next. Resume the queue after a failed turn. Edits keep their place, and the order is shared across clients and saved across gateway restarts.

While a turn runs, the queue icon in the running line opens the queue.

| Action | Desktop or phone |
|---|---|
| Move it | Drag the row. On a phone, hold it first. On a keyboard, select its text and press **↑** or **↓**. |
| Edit it | Select its text. |
| Remove it | Bin |

### Send queued messages together

Each queued message shows the number of the turn that it will run in, such as **T2**. The numbers go on from the running turn and change when the queue changes.

The first message is the next turn. To send more messages with it, pull the line under it down by its handle. All messages under one number start together when the running turn ends. The others run after that turn, one by one. You can also drag one message to just above the line. On a keyboard, select the line and press **↑** or **↓**.

To make a message wait for its own turn again, move the line up. Commands starting with `/` or `!` always run in their own turns.

### Send a queued message now

To add a message to the running turn, select **Steer** on a single queued message, or press **C-x q s** for the whole queue. **Steer** stays pressed until the turn reads the message. Select it again to make the message wait. If the running turn ends first, these messages start the next turn together.

To skip the queue with a new message, hold the send button on a phone or press **Ctrl+Enter** or
**⌘Enter** on a keyboard.

Vis shows messages that joined a turn under **You**, with **(from queue)** and the time that they reached the turn at the right. The message has a light tint. Images survive app reloads.

### Cancel a turn

Press **Esc** or **Ctrl+G**. Vis moves queued messages into one draft. Submit it to run them. The cancelled message stays in the conversation. Press **↑** to recall it.

### Quit

| State | Ctrl+C |
|---|---|
| Nothing typed, nothing running | Quits |
| A draft in the composer | Clears the draft. A second press quits |
| A turn is running | Cancels the turn |
| A cancel is in progress | Quits immediately |

## Find a saved session

Search titles or conversation text. Results show project, Private Space, and status (`IDLE`, `NEW`, or `LIVE`).

Messages appear to the right, or below the list on a phone or narrow app window. Matches highlight search terms. Before you type or when no message matches, you see recent messages.

### In the desktop or phone app

Choose a session under its project and Private Space. For search, use **Search sessions**, **Ctrl+/** even in a text box, or **/** outside one. On a phone, pull down the session list. The dialog keeps the list behind it in place.

Recent sessions appear first. Text search includes archives. The count is under the filters. Scroll for more results. If loading fails, use **Try again** below the last result.

| Menu | Scope |
|---|---|
| **Machine** | Appears when you add more than one machine. Choose one that answers. |

The dialog previews the first result. Select another to preview it. Select it again, choose **Open**, or choose a message to open it. Before typing, one click opens a recent session. Close with **Esc** or the close button.

## Add, rename, or move a project

Vis shows the project name, which starts as the folder name. Changing folders keeps sessions and leaves files in place.

| Where | Action |
|---|---|
| Desktop or phone | Use the folder icon by **+** to add a folder. Right-click a project or open its three-dot menu for **Rename project**, **Change folder**, **Settings**, or **Delete project**. |

## Fork a session

After the first turn, fork to copy the conversation. The original conversation and project files stay in place, including edits made after the turn you fork from.

### Fork the whole conversation

Use **Ctrl+X s f** for the current session, **Ctrl+F** on another in the switcher, or **Fork** in the app's session actions. Vis opens the fork.

### Fork from an earlier turn

The fork keeps the selected turn and all turns before it. Each turn starts with your message and includes Vis's work on it.

| Where | Action |
|---|---|
| App | Choose **Fork from this turn** on a finished answer. |

### What a fork keeps

| Part | In the fork |
|---|---|
| Conversation | The copied turns, with the work that Vis did and the files attached to them |
| Title | The original title, then `(fork)`. Rename the fork to tell the two sessions apart |
| Project and Private Spaces | The same as the original session |
| Settings | Your global and [project settings](configuration.md#project-and-session-settings), without the settings that you changed for the original session only |
| A turn that still runs | The turn as it is at the moment of the fork. The copy shows **Forked from this point.** The turn continues in the original session |

## Organize sessions into Private Spaces

A Private Space is a named place for sessions. It shows a name, color, and count. Expand or collapse it. It does not belong to a project, so it can hold sessions of several projects. A session keeps its one project and can be in several Private Spaces. Each space has [its own Council log](council.md#local-council-scope-and-history).

| Action | Desktop or phone |
|---|---|
| Create | **Spaces** header **⋮**, then **New Space** |
| Manage | The menu of the space: rename, recolor, archive, delete, or select its sessions |
| Find archived spaces | Choose **Show archived Spaces** in the **Spaces** menu |
| Add a session | **Spaces…** in the session menu, or drag the row to a space. It stays in its other spaces. |
| Take a session out | **Remove from Space** on its row in that space, or clear its mark in **Spaces…** |
| Start a session in a space | **New session…** in the menu of the space, then choose the project. **Import snapshot…** asks the same. |

When deleting a Private Space, choose whether to delete its sessions or keep them. Sessions that are also in another space are never deleted.
A session is hidden with its spaces only when all of them are archived.

Existing named Groups appear as Private Spaces, including empty and archived ones. They keep
their IDs, sessions, and Council logs. Settings saved on a Group move to its sessions. Private Spaces stay local and work without federation.
Creating one does not create a shared space or invite anyone.

## Rename, star, archive, or delete a session

Deletion is permanent. Vis asks before deleting projects, Private Spaces, or sessions.


Stars are shared across clients. Archived sessions appear when you choose to show them.

## Manage sessions from the command line

`vis-agent sessions` reads local sessions even if your terminal uses a remote gateway. Use a full ID or a unique prefix from `vis-agent sessions list`.

```bash
vis-agent sessions list                   # saved sessions and their ids
vis-agent sessions search "release notes" # search conversation text
vis-agent sessions show 3a7b2c1d          # one session's details and turns
vis-agent sessions delete 3a7b2c1d        # permanent
```

`vis-agent sessions fork` records a branch point in the same session. `vis-agent sessions show` lists it. For a separate copy, [fork in the app](#fork-a-session).

## Export a session

Exports can contain private data. [Review the file before sharing it](reporting-bugs.md#sharing-a-transcript). After the first turn, choose a format.

| Format | Contents |
|---|---|
| **HTML** | Self-contained browser page |
| **Markdown** | Turns and tool calls |
| **Snapshot** | `.vissnap` file to [import as a new session](#move-a-session-to-another-computer) |

| Where | How to export |
|---|---|
| Desktop | Session actions, **Export**. Vis opens the new folder in **Vis Artifacts** under downloads. Click the path in the notice to show the file again. |
| Phone | Session actions, **Export**. Vis opens the share sheet. |
| Browser | The file goes to downloads. |

On desktop or in a browser with file sharing, Vis asks whether to keep or share the file.

### Export from the command line

```bash
vis-agent sessions export <SESSION-ID> [--md | --atif | --html PATH | --snapshot PATH]
```

### Markdown

Markdown is the default and goes to stdout.

```bash
vis-agent sessions export 3a7b2c1d > session.md
```

### ATIF JSON

`--atif` prints one ATIF v1.8 JSON document with turns, calls, token counts, and subagent conversations.

```bash
vis-agent sessions export 3a7b2c1d --atif > session.json
```

Attachments list names, media types, and sizes. The export skips file contents and model-only attachments and cuts text at 20,000 characters.

Vis replaces these values with `[REDACTED]`.

- Known provider keys and tokens, the gateway token, secret settings, and credentials from the environment, project `.env`, and `environment:`.
- Private keys, URL passwords, `Authorization` and `Cookie` values, recognized API keys and tokens, and Base64 text containing these credentials.

Check for other private data before sharing. Import an ATIF trajectory with:

```bash
vis-agent sessions import session.json
```

Vis creates a session with the conversation and subagent conversations. Tool call records stay inert. To move attachments and state, [use a snapshot](#move-a-session-to-another-computer).

### HTML

`--html` writes a self-contained page. Select a subagent row for its conversation and use the path at the top to go back. Vis creates missing directories and adds `.html` if needed.

```bash
vis-agent sessions export 3a7b2c1d --html report.html
```

## Move a session to another computer

A `.vissnap` file saves the full conversation, tool output, and attachments. It uses the [ATIF redaction rules](#atif-json) for text, tool records, and text files. Binary files stay unchanged. Check before sharing and set secrets again after import.

1. Export on the first computer. Vis adds `.vissnap` if the path has no plugin.

   ```bash
   vis-agent sessions export 3a7b2c1d --snapshot work.vissnap
   ```

2. Copy `work.vissnap` to the other computer.
3. Import from the project folder.

   ```bash
   cd ~/code/shop
   vis-agent sessions import work.vissnap
   ```

4. Open the ID printed by the import.

   ```bash
   vis-agent sessions show <NEW-SESSION-ID>
   ```

| Where | How to import |
|---|---|
| Desktop, phone, or browser | In the project **Sessions** actions, choose **Import snapshot** and pick the file. To import into a Private Space, use its actions. |

The command imports into the current folder by default.

| Option | Effect |
|---|---|
| `--root DIR` | Use `DIR` as the project folder. |
| `--space ID` | Import into the Private Space with that ID. A space has no folder of its own. |
| `--key KEY` | Import once. Repeating the key prints the first session. |

The import uses the new computer's permissions. **Session snapshot limit** defaults to 1 GiB. See [snapshot contents, limits, and API calls](sessions-api.md#save-and-restore-a-session-snapshot).

[Keyboard shortcuts](keyboard-shortcuts.md) · [Connect an app](quickstart.md#connect-an-app) · [Slash commands and Bash shortcuts](project-instructions.md)
