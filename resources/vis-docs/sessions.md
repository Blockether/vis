# Sessions

Vis saves each conversation as a session you can reopen or fork. To manage sessions from code, use the [Sessions API](sessions-api.md).

## When to use

- [Send a correction](#send-a-queued-message-now) during a turn.
- [Find a saved conversation](#find-a-saved-session).
- [Copy a conversation](#fork-a-session) to try another approach.

## Use hands-free voice

Hands-free voice listens while answers play. This experimental mode works in English only. Vis submits a complete utterance after 1,100 milliseconds of silence. Partial transcripts never start work. Spoken follow-ups reach the running voice task at its next step. Other requests use the normal queue.

### Start a conversation

Use Companion in a desktop browser with local VibeVoice streaming ASR and Pocket speech models on the gateway. Each gateway supports one live voice session.

1. Open a session and choose **Start hands-free voice**.
2. Allow microphone access. Speak when you see **Listening**.

The browser must report echo cancellation on. Capture stops if it reports off or unknown. The check cannot measure sound quality.

Use dictation or text in the TUI or when local speech is unavailable. Hands-free voice uses local speech only.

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

Read the [model and voice terms](#model-and-voice-terms) before downloading. Allow about 2.84 GB on the configured gateway, plus runtime files and project files.

```bash
vis-agent speech models licenses
vis-agent speech models download --vibevoice-asr --pocket-tts
vis-agent speech models status
```

The Pocket download includes reference clips. Live readiness requires both models, clips, and the native speech runtime. Install them before starting voice. The general status command checks neither live readiness nor sound quality.

### Model and voice terms

Keep attribution when redistributing modified weights or clips. Each component has its own terms.

| Component | Terms and source |
|---|---|
| VibeVoice ASR weights | MIT. [Pinned model card](https://huggingface.co/microsoft/VibeVoice-ASR-Streaming-1.5B/blob/4262d23d8a539a6530cf64fbd0b1751ef9a30853/README.md) |
| Pocket weights | CC BY 4.0. Vis exports checkpoint `b6369a24`. [Kyutai Pocket TTS](https://huggingface.co/kyutai/pocket-tts) |
| Reference clips | Alba and VCTK are CC BY 4.0. Marius and Javert are CC0. The pack excludes noncommercial EARS and Expresso voices. [Pinned voice catalogue](https://huggingface.co/kyutai/tts-voices/blob/323332d33f997de8394f24a193e1a76df720e01a/README.md) |
| Code | Pocket, VibeVoice, and ONNX Runtime are MIT. sherpa-onnx is Apache 2.0. Weight and voice terms still apply. |

The VibeVoice guide gives a research-use warning separate from the model card's MIT license. It calls for more testing before commercial or real-world use. The pilot has yet to qualify the models for production. [VibeVoice guide](https://github.com/microsoft/VibeVoice#-risks-and-limitations)

Pocket bars unlawful or deceptive use and voice cloning without explicit lawful consent. Its raw card requires sign-in. The Vis pack needs no Hugging Face login, and publisher notices still apply. Check rights for recordings you import.

### Read and hear the answer

Vis speaks the same conversation text it shows. Diagrams, code, links, and documents stay on screen. Ask for a diagram without ending voice mode.

Vis ends with a spoken result or question. Progress is separate. Ask for a silent reply to see the result without speech.

### Control capture, speech and tasks

| Companion control | Effect |
|---|---|
| **Mute microphone** | Stop capture. Speech from before the mute still becomes a request. |
| **Unmute microphone** | Resume capture from the interface. A muted microphone cannot hear an unmute command. |
| **Stop speech** | Stop playback and clear queued audio. The task continues. |
| **Mute speech** | Mute output separately from input. |
| **End voice mode** | Close voice devices. Tasks continue. |
| **Cancel voice task** | Request normal task cancellation. Completed actions stay in place. |
| **Send now** | Pass queued messages to the running task at its next step. |

Say "Stop speaking" or "End voice mode" for the same audio controls. Misheard commands can become requests. Synthetic tests missed some "End voice mode" commands. Use the interface if a command fails.

After a follow-up reaches a task, new replies can speak. Interrupted speech stays skipped. Tasks started outside voice mode can answer in text.

Interruptions leave tool calls and approvals alone. Use the authenticated form for approvals and questions even in voice mode.

### Recover from a voice failure

| If | Do this |
|---|---|
| Speech is unavailable | Check both local models and the Pocket voice assets on the gateway. |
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

| Where | New session | New session in a group |
|---|---|---|
| Terminal | **Ctrl+X s n** | Select the group in [Projects](#find-a-saved-session) and press **n**. |
| Desktop or phone | **New session** | Choose **+** in the group header. |

A new group session opens at the top.

## Change the directory of a session

Use `/cd` to see where Bash, file tools, and search start. Pass an existing directory. Relative paths start from the current directory.

```text
/cd ~/projects/api
```

The change takes effect next turn and leaves files in place. A session in a project moves to the new directory's project, or leaves its project and group if the directory has no project.

## Keep temporary files separate

Vis gives each session a scratch directory under its state directory.

| Where | Scratch path |
|---|---|
| Bash and sandbox Python | `TMPDIR` and `VIS_SESSION_TMPDIR` |
| Extension processes | `context.call_env()`. Pass the path as an option if the program ignores `TMPDIR`. |

Move files you want to keep into the project. Run `git worktree remove` on a temporary worktree before cleanup to remove its Git record.

Vis clears scratch after session deletion and managed processes stop, or after 7 days without a turn if nothing claims it. Open environments, managed Bash processes, and managed REPLs hold claims. Untracked detached processes hold none.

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
| Each step as its own Activity | Turn off **Compact mode** in Settings. Each app and the terminal store the choice separately. |
| Older steps in a large turn | Scroll up in the desktop or phone app. On error, choose **Try again**. |

### Find and cancel a Task

A Task is one operation, such as Bash or a tool call. **Background** lists Tasks in the open session. Calls Vis waits for show after 3 seconds. Other Tasks show at once. Find subagents in the agent team.

In the terminal, expand **TEAM** in a past turn to see each agent’s last progress note, status, and work time. Select an agent with a session to open its conversation. These rows stay available if the leader’s turn fails.

| Action | How |
|---|---|
| See running count | Check the chip under the message box, such as **■ 2 background**. |
| Open Background | Select the chip or press **Ctrl+X b b**. Each row gives the command or tool name and elapsed time. |
| Open a live view | Select its app row or press **Enter** on it in the terminal. |
| Stop one Task | Choose **stop** on its row. The turn continues. [Background keys](keyboard-shortcuts.md#use-background-in-the-terminal) |
| Stop all Tasks and running subagents | Choose **stop all** or press **Ctrl+X b s**. Confirm with **Enter** or leave them running with **Esc**. |

**stopping…** stays until the Task ends. Then the row leaves **Background**. Its changes stay. When a subagent's turn ends, Vis stops its Bash processes, REPLs, and Tasks.

### Queue a message

Press **Enter** to start a turn or add the message to the bottom of the queue under progress. The oldest runs next. Resume the queue after a failed turn. Edits keep their place, and the order is shared across clients and saved across gateway restarts.

| Action | Terminal | Desktop or phone |
|---|---|---|
| Select a row | **Ctrl+X q e**, then **↑** or **↓** | Use the row controls. |
| Move it | **Shift+↑** or **Shift+↓**, or **K** and **J** | **Move up** or **Move down** |
| Edit it in the composer | **Enter** on the row | Pencil |
| Remove it | **Delete** | Bin |
| Recall the bottom message | **↑** in an empty composer | |

### Send a queued message now

| Where | Whole queue | One row |
|---|---|---|
| Terminal | **Ctrl+X q s** | **Send** or **Ctrl+X q** plus the row number, starting at 1 |
| Desktop or phone | **Send all now** | **Send** |

**next iter** marks a sent row. Choose **Unsend** to make it wait for the next turn. The running turn reads marked messages and images in queue order at its next step. Vis shows each as **You** under **Queued · sent now · iter N**, with the receiving iteration. Images survive app reloads.

If the running turn ends first, sent messages start their own turns before the remaining queue. Commands starting with `/` or `!` stay queued for separate turns.

### Cancel a turn

Press **Esc** or **Ctrl+G**. Vis moves queued messages into one draft. Submit it to run them. The cancelled message stays in the conversation. Press **↑** to recall it in the terminal.

### Quit

| State | Ctrl+C |
|---|---|
| Nothing typed, nothing running | Quits |
| A draft in the composer | Clears the draft. A second press quits |
| A turn is running | Cancels the turn |
| A cancel is in progress | Quits immediately |

## Find a saved session

Search titles or conversation text. Results show project, group, and status (`IDLE`, `NEW`, or `LIVE`). Project and group filters also apply to recent sessions. Select several groups to match any of them within the project.

Messages appear to the right, or below the list on a phone or narrow app window. Matches highlight search terms. Before you type or when no message matches, you see recent messages.

### In the terminal

Press **Ctrl+X s s** to open the switcher. Type to search, then select with **↑** or **↓** and open with **Enter**. In the terminal, messages stay on the right, newest turn first, with time and author (**You** or **Vis**). A note marks a search with no matching messages.

| Keys in the switcher | Action |
|---|---|
| Ctrl+P | Choose one project or all projects. All projects clears groups. |
| Ctrl+G | Choose groups when the project has them. Clear the selection for all groups. |
| Ctrl+N | Start a session. |
| Ctrl+F | Fork the selected session. |
| Ctrl+S | Star or unstar it. |
| Ctrl+D | Delete it after confirmation. |
| Ctrl+X | Export it to a file. |
| Esc | Close the switcher. |

**Ctrl+X b w** opens **Projects**, including sessions from the connected gateway you haven't opened. New entries appear on their own and the selected row keeps focus while listed.

| In Projects | Action |
|---|---|
| **↑** or **↓**, then **Enter** | Select a project, group, or session. Expand the row or resume the session. |
| **?** | Show all Projects keys. Menu choices act on the selected row. With mouse support, click rows or choices, or right-click a row for its menu. |
| **/** | Search across all pages. Select a result-page row for more matches. **Esc** restores the previous folds and page. |
| Page controls | See more sessions and groups. |

### In the desktop or phone app

Choose a session under its project and group. For search, use **Search sessions**, **Ctrl+/** even in a text box, or **/** outside one. On a phone, pull down the session list. The dialog keeps the list behind it in place.

Recent sessions appear first. Text search includes archives. The count is under the filters. Scroll for more results. If loading fails, use **Try again** below the last result.

| Menu | Scope |
|---|---|
| **Machine** | Appears when you add more than one machine. Choose one that answers. |
| **Project** | Choose one project. **All projects** clears groups. |
| **Groups** | Appears when the project has groups. The menu stays open for multiple selections. **All groups** clears them. |

The dialog previews the first result. Select another to preview it. Select it again, choose **Open**, or choose a message to open it. Before typing, one click opens a recent session. Close with **Esc** or the close button.

## Add, rename, or move a project

Vis shows the project name, which starts as the folder name. Changing folders keeps sessions and leaves files in place.

| Where | Action |
|---|---|
| Projects in the terminal | Select the project. **R** renames it. **F**, a path, and **Enter** change its folder. |
| Desktop or phone | Use the folder icon by **+** to add a folder. Right-click a project or open its three-dot menu for **Rename project**, **Change folder**, **Settings**, or **Delete project**. |

## Fork a session

After the first turn, fork to copy the conversation. The original conversation and project files stay in place, including edits made after the turn you fork from.

### Fork the whole conversation

Use **Ctrl+X s f** for the current session, **Ctrl+F** on another in the switcher, or **Fork** in the app's session actions. Vis opens the fork.

### Fork from an earlier turn

The fork keeps the selected turn and all turns before it. Each turn starts with your message and includes Vis's work on it.

| Where | Action |
|---|---|
| Terminal | **Ctrl+X s t** opens **Fork session at…**. Type to filter starting messages. Select the last turn to keep and press **Enter**. |
| App or terminal with mouse support | Choose **Fork from this turn** on a finished answer. In a narrow terminal it reads **Fork**. |

### What a fork keeps

| Part | In the fork |
|---|---|
| Conversation | The copied turns, with the work that Vis did and the files attached to them |
| Title | The original title, then `(fork)`. Rename the fork to tell the two sessions apart |
| Project and group | The same as the original session |
| Settings | Your global, project, and group [settings](configuration.md#project-group-and-session-settings), without the settings that you changed for the original session only |
| A turn that still runs | The turn as it is at the moment of the fork. The copy shows **Forked from this point.** The turn continues in the original session |

## Organize sessions into groups

A group holds sessions in one project and shows a name, color, and count. Expand or collapse it. Groups set which sessions can talk in [Council](council.md#groups-and-settings).

| Action | Desktop or phone | Terminal Projects |
|---|---|---|
| Create | Project header **⋮**, then **New group** | **G** on a project, **Groups**, or **Sessions** row |
| Manage | Header menu to rename, recolor, delete, or file sessions on the page | On a group, **R** renames, **c** recolors, **A** archives, **D** deletes |
| Move sessions | **Move to...** or drag the row to a group header | **m** on one session. For several, mark with **Space**, then press **m** on the group. **Ctrl+X s m** moves the open session. |

When deleting a group, choose whether to delete its sessions or return them to the project's ungrouped list.

## Rename, star, archive, or delete a session

Deletion is permanent. Vis asks before deleting projects, groups, or sessions.

| Desktop or phone action | Terminal Projects key |
|---|---|
| **Rename** | **R** |
| **Star** | **f** |
| **Archive** | **A** |
| **Delete** | **D** |
| | **d** shows details, **v** shows archived sessions, **V** shows archived groups. |

Stars are shared across clients. Archived sessions appear when you choose to show them.

## Manage sessions from the command line

`vis-agent sessions` reads local sessions even if your terminal uses a remote gateway. Use a full ID or a unique prefix from `vis-agent sessions list`.

```bash
vis-agent sessions list                   # saved sessions and their ids
vis-agent sessions search "release notes" # search conversation text
vis-agent sessions show 3a7b2c1d          # one session's details and turns
vis-agent sessions delete 3a7b2c1d        # permanent
```

`vis-agent sessions fork` records a branch point in the same session. `vis-agent sessions show` lists it. For a separate copy, [fork in the terminal or app](#fork-a-session).

## Export a session

Exports can contain private data. [Review the file before sharing it](reporting-bugs.md#sharing-a-transcript). After the first turn, choose a format.

| Format | Contents |
|---|---|
| **HTML** | Self-contained browser page |
| **Markdown** | Turns and tool calls |
| **Snapshot** | `.vissnap` file to [import as a new session](#move-a-session-to-another-computer) |

| Where | How to export |
|---|---|
| Terminal | **Ctrl+X s e** for this session, **Ctrl+X** on a switcher row, or **e** in Projects. The file goes to **Vis Artifacts** under downloads. Click its name in the notice to open the folder. |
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

1. Export on the first computer. Vis adds `.vissnap` if the path has no extension.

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
   vis-agent tui --session-id <NEW-SESSION-ID>
   ```

| Where | How to import |
|---|---|
| Desktop, phone, or browser | In the project **Sessions** actions, choose **Import snapshot** and pick the file. To import into a group, use its actions. |
| Terminal | **Ctrl+X s i**, then the file path. If the project has groups, choose its sessions or a group. In **Projects**, **i** imports into the selected project or group. |

Both open the new session. The command imports into the current folder by default.

| Option | Effect |
|---|---|
| `--root DIR` | Use `DIR` as the project folder. |
| `--group ID` | Import into that group. Without `--root`, use the group's project folder. |
| `--key KEY` | Import once. Repeating the key prints the first session. |

The import uses the new computer's permissions. **Session snapshot limit** defaults to 1 GiB. See [snapshot contents, limits, and API calls](sessions-api.md#save-and-restore-a-session-snapshot).

[Keyboard shortcuts](keyboard-shortcuts.md) · [Connect an app](quickstart.md#connect-an-app) · [Slash commands and Bash shortcuts](project-instructions.md)
