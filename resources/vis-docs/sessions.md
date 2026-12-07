# Sessions

Vis saves each conversation as a session, so you can close the app and continue later. You can also
fork a session to try another approach without changing the original conversation.

## When to use

- **You want to talk without pressing a button for each request.** Try [hands-free voice](#use-hands-free-voice).
- **You think of a follow-up while Vis is still working.** Send it now. It
  [waits in the queue](#queue-a-message).
- **Vis must read your correction before the turn ends.**
  [Send the queued message now](#send-a-queued-message-now).
- **Vis is going in the wrong direction and you want to stop it.**
  [Cancel the turn](#cancel-a-turn).
- **You want to stop one operation without stopping the turn.**
  [Find and cancel a Task](#find-and-cancel-a-task).
- **You want to leave the session.** [Quit](#quit) lists what **Ctrl+C** does in each state.
- **The session must work in another directory.**
  [Change the directory of the session](#change-the-directory-of-a-session).
- **You need a conversation from last week.** [Find the session](#find-a-saved-session).
- **Your program must create sessions, send messages, or find saved sessions.** Read
  [Sessions API](sessions-api.md).
- **You want to try another approach without losing this conversation.**
  [Fork the session](#fork-a-session).
- **The last few turns went wrong and you want to go back.**
  [Fork from an earlier turn](#fork-from-an-earlier-turn).
- **Your project has more sessions than you can scan.**
  [Put them into groups](#organize-sessions-into-groups), star the ones that you use most, and
  [archive](#rename-star-archive-or-delete-a-session) the finished ones.
- **You want to share a conversation or keep a readable transcript.**
  [Export the session](#export-a-session).
- **You want to continue a conversation on another computer.**
  [Move the session](#move-a-session-to-another-computer).
- **A bug report needs the conversation that shows the problem.** Export it, then remove private
  details as [Reporting a bug](reporting-bugs.md#sharing-a-transcript) describes.
- **You want another session to help or to review the work.** Read [Council](council.md).

## Use hands-free voice

Hands-free voice listens while answers play, so you can speak without pressing a button for each
request. This experimental mode works only in English. Vis submits a complete utterance after 1,100
milliseconds of silence. Partial transcripts do not start work.

A spoken follow-up reaches a running voice task at its next step. Other requests use the normal
queue.

### Start a conversation

You need a desktop browser and a gateway with local VibeVoice streaming ASR and Pocket speech
models. The gateway runs one live voice session at a time.

1. Open a session in Companion in a desktop browser.
2. Choose **Start hands-free voice**.
3. Allow microphone access.
4. Wait for **Listening**, then speak.

The browser must report that the microphone track has echo cancellation. Capture stops if the
setting is off or unknown. The check does not measure acoustic quality.

Use dictation or text in the TUI or when local speech is unavailable. Vis does not switch hands-free
voice to cloud or operating-system speech.

### Test voice on a phone

The native iOS app and Android 12 or later support mobile tests, but mobile browsers do not. Each
test needs your explicit consent. Simulator tests do not measure microphone, speaker, or echo
performance on a physical device.

1. Keep Companion open and set a low speaker volume.
2. Select **Enable mobile audio testing**.
3. Choose **Start mobile voice test**.
4. Allow microphone access and wait for **Listening**.

iOS uses system voice processing. Android uses its communication audio path and requires an active
acoustic echo canceller. If echo cancellation fails to start, voice stops instead of using an
unprocessed microphone. Recognition and synthesis still run on the gateway, not on the phone.

Before regular use, test each device and audio route:

- Check that the microphone does not pick up an answer and submit it as a new request.
- Speak during playback. Check that the answer stops and Vis gets your request.
- Mute the microphone. Check that Vis hears nothing and can still play new answers. The iPhone
  microphone indicator stays on until you end voice mode.
- Change the audio route or leave the app. Check that voice stops.

Muting or unmuting can interrupt speech because the app rebuilds its audio path. Voice stops if you
leave the app, lock the screen, change the audio route, or get an audio interruption. Return to the
app and start a new test. Test Bluetooth and speakerphone by hand. Consent does not qualify a device
for regular use.

### Prepare local models

Read [Model and voice terms](#model-and-voice-terms) before the download. The commands install
assets on the configured gateway, which may be on a different computer. Allow about 2.84 GB for
downloads, plus runtime files and session files.

```bash
vis-agent speech models licenses
vis-agent speech models download --vibevoice-asr --pocket-tts
vis-agent speech models status
```

The Pocket download includes the reference clips. The live readiness check requires both models, the
clips, and the native speech runtime. Voice does not download assets at startup. The general status
command does not check live readiness or acoustic quality.

### Model and voice terms

Code, weights, and recordings have separate terms. Keep attribution when you redistribute modified
weights or clips.

| Component | Terms and source |
|---|---|
| VibeVoice ASR weights | [Pinned model card](https://huggingface.co/microsoft/VibeVoice-ASR-Streaming-1.5B/blob/4262d23d8a539a6530cf64fbd0b1751ef9a30853/README.md): MIT. |
| Pocket weights | [Kyutai Pocket TTS](https://huggingface.co/kyutai/pocket-tts): CC BY 4.0. Vis exports checkpoint `b6369a24` itself. |
| Reference clips | [Pinned voice catalogue](https://huggingface.co/kyutai/tts-voices/blob/323332d33f997de8394f24a193e1a76df720e01a/README.md): Alba and VCTK clips are CC BY 4.0. Marius and Javert are CC0. |
| Model and runtime code | Pocket, VibeVoice and ONNX Runtime use MIT. sherpa-onnx uses Apache 2.0. These code licenses do not replace weight or voice terms. |

The [VibeVoice guide](https://github.com/microsoft/VibeVoice#-risks-and-limitations) recommends more
tests before commercial or real-world use. Its research-use warning is separate from the model
card's MIT label. The Vis pilot does not qualify the models for production.

The Pocket publisher's notice prohibits unlawful or deceptive use and voice cloning without explicit
lawful consent. Its raw model card requires sign-in. The Vis asset pack does not require a Hugging
Face login, but the publishers' notices still apply. The clips exclude the noncommercial EARS and Expresso
voices. Review the rights for any recordings you import.

### Read and hear the answer

Vis displays and speaks the same conversation text. Diagrams, code, links, and documents stay on
screen without speech. Ask for a visual explanation, such as a diagram, without ending the
conversation.

Unless you ask for a silent reply, Vis ends with a conversational result or question. Earlier
progress does not count as the final answer. Ask for a silent reply to see the result without
hearing it.

### Control capture, speech and tasks

These controls affect audio, not the running task:

| Action | Companion | Effect |
|---|---|---|
| Mute input | **Mute microphone** | Stop capture. Speech from before the mute still becomes a request. |
| Resume input | **Unmute microphone** | Start capture again. |
| Stop output | **Stop speech** | Stop old speech, not the agent task. |
| End conversation | **End voice mode** | Close voice devices, not agent tasks. |

A muted microphone cannot hear an unmute command. Resume from the interface. In Companion,
**Mute speech** controls output separately. **Cancel voice task** requests normal task cancellation,
which does not undo completed actions.

Say "Stop speaking" to stop playback or "End voice mode" to close voice without cancelling tasks. If
recognition gets a command wrong, Vis can treat it as a request. Use the interface instead.
Synthetic tests missed some "End voice mode" commands.

**Send now** passes queued messages to the running task at its next step. It does not start a
separate task. After a voice follow-up reaches that task, new replies can speak again, but
interrupted speech does not replay. Tasks started outside voice mode can still answer in text.

Consequential actions still require the same approvals in voice mode. An interruption does not
approve an action or cancel tools. If Vis asks for approval or an answer,
use the authenticated form. Voice cannot answer forms.

### Recover from a voice failure

| If | Do this |
|---|---|
| Speech is unavailable | Check that the gateway has both local models and the Pocket voice assets. |
| Another voice session is active | End it before you start another. |
| The connection or audio device fails | Return to text and check task history before you repeat the request. Work can continue even if voice goes silent. |
| Capture mutes because speech input falls behind | Unmute when ready. Repeat only requests with a rejection receipt. Admitted tasks continue. |

When input falls behind, unfinished utterances get rejection receipts and do not start tasks. The
session keeps queue counts and processing times, not audio.

If the reply format is invalid, Vis attempts one repair without repeating completed tool calls. If
the repair fails, Vis shows a notice and plays a short notice. Completed work keeps its status.
Check visible results before you repeat the request.

If the gateway loses live voice state, check the session history before you repeat the request. To
find out what receipts survive a failure, read
[Read receipts and end the lease](sessions-api.md#read-receipts-and-end-the-lease).

### Privacy and experimental limits

The gateway handles recognition and synthesis, but a hosted agent can still receive admitted text.
Raw PCM is transient. Admitted text, speech metadata, and playback receipts stay in session history.
A receipt estimates what played. It does not prove that you heard it.

Keep the client visible and active. Native mobile audio is test-only. Vis does not capture audio in
the background or while the screen is locked. Stop speech to clear queued audio. The model may
finish work on its current text chunk first, so the next spoken answer can take longer.

Test speaker echo, simultaneous speech, headsets, and Bluetooth on real devices. Automated tests do
not establish acoustic quality or latency percentiles. The current ASR starts with a 3.467-second
window and advances in 2.933-second steps. Vis does not guarantee a response in two seconds or an
interruption in 200 milliseconds.

End voice mode to stop capture and speech. You can still use dictation, manual replay, and text. For
lifecycle calls and admission recovery, read
[Live voice sessions](sessions-api.md#live-voice-sessions).

## Start a new session

Choose where to start the session:

- In the terminal, press **Ctrl+X s n**. To start in a group, select it in
  [Projects](#find-a-saved-session) and press **n**.
- In the desktop or phone app, choose **New session**. To start in a group, choose the **+** in its
  header.

A new group session opens at the top of the group.

## Change the directory of a session

Bash, file tools, and search start in the session's directory. Send `/cd` to see it or `/cd` with a
path to change it:

```text
/cd ~/projects/api
```

The directory must exist. A relative path starts from the session's current directory. Vis uses the
new directory on the next turn and leaves files in the old one alone.

If the session belongs to a project, it moves to the project of the new directory. If no project has
that directory, the session leaves its project and group.

## Keep temporary files separate

Vis gives each session a scratch directory in the state directory. Bash and sandbox Python get the
path in `TMPDIR` and `VIS_SESSION_TMPDIR`. To pass the path to a process, read it with
`context.call_env()` in your extension. For a program that ignores `TMPDIR`, pass the path in its own option.

Move files you want to keep into your project. Before cleanup, use `git worktree remove` on a
temporary Git worktree so Git also removes its record.

Vis clears scratch files after you delete the session and its managed processes stop. A cleanup
check also clears scratch after 7 days without a turn if nothing still claims the directory. Open
environments,
managed Bash processes, and managed REPLs hold claims. Detached processes that Vis does not track do
not hold claims.

## Control a running session



### Follow progress

As Vis works, each progress note gets a digest row for the steps after that note. A row such as
`1 mutation · 3 observations` counts calls by kind. It also shows running, failed, and cancelled
calls and the time the steps took. A step you stop counts as a failure, so the row turns red.

| Kind of call | Meaning |
|---|---|
| Mutation | Changes something, for example a file. The count always shows, also when it is 0 |
| Observation | Only reads |
| Verification | Checks the work, for example with tests |
| External action | Reaches outside the computer that runs Vis |

Open the digest for thinking, code, and Activity. A closed digest still shows failures, files, and
images. Only the open digest shows the Interrupted message for a stopped step.

A closed row with live views ends in **live**, for example `1 mutation · 1 running · live`. Select
**live** to open the newest running view, or the newest recording if none is running.

To see each step as a separate Activity, turn off **Compact mode** in Settings. Each app and the
terminal store the choice separately.

The desktop and phone apps show only the newest steps of a large turn at first. Scroll near the
earlier steps to load them. If the load fails, the app shows the error and **Try again**.

### Find and cancel a Task

A Task is one operation, such as a Bash command or a tool call. **Background** shows Tasks in the
open session. Tasks that Vis does not wait for appear at once. Calls that Vis waits for appear after
3 seconds. Find subagents in the agent team instead.

1. Check the chip under the message box, such as **■ 2 background**. Its number counts running
   Tasks.
2. Select the chip or press **Ctrl+X b b**. Each row shows the command or tool name and how long it
   has run.
3. Select **stop** on the row to request a stop of that Task, not the turn. For terminal controls,
   see
   [Background keys](keyboard-shortcuts.md#use-background-in-the-terminal).

To open a Task's live view, select its row in the app or press **Enter** on it in the terminal.

To stop all Tasks and running subagents, select **stop all** or press **Ctrl+X b s**. Confirm with
**Enter**, or press **Esc** to keep them running.

**stopping…** means the Task has not ended. The row leaves **Background** when the Task ends, but
any changes it made stay. At the end of a subagent's turn, Vis stops the Bash processes, REPLs, and
Tasks that the subagent started.

### Queue a message

Press **Enter** to send. The message starts a turn if Vis is idle. Otherwise, it joins the bottom of
the queue under the progress display. The first message in the queue runs next. After a failed turn,
resume the queue to continue. The gateway keeps the queue and its order after a restart.

Use these controls to edit, move, or remove queued messages:

- In the terminal, press **Ctrl+X q e** to select a row. Use **↑** or **↓** to change rows. Move the
  row with **Shift+↑** or **Shift+↓**, or with **K** and **J**. Press **Enter** to edit it in the
  composer or **Delete** to remove it. In an empty composer, press **↑** to bring back the bottom
  queued message.
- In the desktop or phone app, choose **Move up** or **Move down** at the start of the row. Use the
  pencil to edit in the composer or the bin to remove the message.

When you send an edited message again, it keeps its place. All terminals and apps show the same
order.

### Send a queued message now

If the running turn needs your correction, send the queued message into that turn:

- In the terminal, press **Ctrl+X q s** to send the whole queue. For one message, click **Send** on
  its row or press **Ctrl+X q** and the row's position, starting at 1.
- In the desktop or phone app, choose **Send all now** in the queue header or **Send** on one row.

The row shows **next iter** and the button changes to **Unsend**. Choose **Unsend** to make the
message wait for the end of the turn again.

The running turn reads the messages and attached images in queue order at its next step. Each
message appears as a normal **You** message under **Queued · sent now · iter N**, where N is the
iteration that received it. The desktop and phone apps show the images after a reload too.

These messages run in separate turns:

- If the running turn ends first, sent messages start their own turns before the rest of the queue.
- Commands that start with `/` or `!` stay in the queue and run in their own turns.

### Cancel a turn

Press **Esc** or **Ctrl+G** to cancel the running turn. Vis brings queued messages back into the
composer as one draft. Submit the draft to run them. The cancelled message stays in the
conversation. To send it again in the terminal, press **↑**.

### Quit

**Ctrl+C** acts on the current state:

| State | Ctrl+C |
|---|---|
| Nothing typed, nothing running | Quits |
| A draft in the composer | Clears the draft. A second press quits |
| A turn is running | Cancels the turn |
| A cancel is in progress | Quits immediately |

## Find a saved session

Search by title or conversation text. Each result shows the project, group, and status, such as
`IDLE`, `NEW`, or `LIVE`. Project and group filters narrow both recent sessions and text results.
Select several groups to search any of them within the selected project.

The terminal switcher and the apps show sessions on the left and messages for the selected session
on the right. Apps stack messages under the list on a phone or in a narrow window. Before you type
or if no message matches, you see the newest messages. Matches highlight your search words.

### In the terminal

1. Press **Ctrl+X s s** to open the session switcher.
2. Type to search.
3. Choose a session with **↑** or **↓** and press **Enter** to open it.

Messages stay on the right even in a narrow terminal. Recent messages appear newest turn first, with
the time and author, **You** or **Vis**. If no message matches, a note above them says so.

The switcher has these keys:

| Keys | What they do |
|---|---|
| Ctrl+P | Choose all projects or one project. All projects also clears the groups |
| Ctrl+G | Choose groups in the chosen project, or select none for all groups. It works only if the project has groups |
| Ctrl+N | Start a new session |
| Ctrl+F | Fork the selected session |
| Ctrl+S | Star or unstar the selected session |
| Ctrl+D | Delete the selected session after you confirm |
| Ctrl+X | Export the selected session to a file |
| Esc | Close the switcher |

To browse by project, press **Ctrl+X b w** to open **Projects**. It lists saved sessions on the
connected gateway, even those you have not opened in this terminal. Select a project, group, or
session with **↑** or **↓**. Press **Enter** to expand the row or resume the session.

Press **?** for the menu of all Projects keys. A menu choice acts on the selected row. If the
terminal reports mouse clicks, click rows or menu items. Right-click a row to open its menu.

With Projects in focus, press **/** to search, even across pages you cannot see. Select a
result-page row to see more matches. Press **Esc** to restore your previous folds and page.

Use the page controls to see more sessions and groups. New entries appear without a refresh. The
selected row keeps focus if it stays in the list.

### In the desktop or phone app

The app lists sessions under their project and group. Choose a session to open it.

Select **Search sessions** in the app bar or press **Ctrl+/**. The shortcut works even in a text
box. If you are not typing, **/** also works. On a phone, pull down the session list to search.
Search opens a dialog without changing the list behind it.

The dialog starts with the most recent sessions first. A text search also finds archived sessions.
The count appears under the menus. Scroll to the end for more results. If they fail to load, choose
**Try again** under the last result.

Use the menus under the search field to set the scope:

- **Machine** appears when you add more than one machine. Choose a machine that answers.
- **Project** selects one project. **All projects** also clears the group selection.
- **Groups** appears if the project has groups. The menu stays open so you can select several.
  **All groups** clears the selection.

The dialog first shows messages from the first result. Select another result to see its messages. To
open it, select it again, choose **Open**, or choose a message. Before you type, select a recent
session once to open it. Press **Esc** or choose the close button to leave the search.

## Add, rename, or move a project

Vis shows only the project name, which starts as the folder name. If you change the folder, the
project keeps its sessions. Vis does not move your files.

In the terminal, select the project in Projects. Press **R** to rename it. To change its folder,
press **F**, type the path, and press **Enter**.

In the desktop or phone app, choose the folder icon next to **+** and select a folder to add a
project. To change an existing project, right-click it or use its three-dot menu. Choose
**Rename project**, **Change folder**, **Settings**, or **Delete project**.

## Fork a session

Fork a session after its first turn to try another approach without changing the original
conversation. A fork copies conversation, not project files. If you fork from an earlier turn, the
changes to your files from later turns stay in place.

### Fork the whole conversation

In the terminal, press **Ctrl+X s f** to fork the current session. For another session, select it in
the switcher and press **Ctrl+F**. Vis opens the fork.

In the desktop or phone app, open the session's actions in the list and choose **Fork**. The app
opens the fork.

### Fork from an earlier turn

A turn is your message and the work Vis did to answer it. The fork includes the turn you choose and
every turn before it.

In the terminal, press **Ctrl+X s t** to open **Fork session at…**. The list shows the message that
started each turn. Type to filter, select the last turn to keep, and press **Enter**.

In an app or a terminal with mouse support, choose **Fork from this turn** in the header of a
finished answer. In a narrow terminal, the button reads **Fork**.

### What a fork keeps

| Part | In the fork |
|---|---|
| Conversation | The copied turns, with the work that Vis did and the files attached to them |
| Title | The original title, then `(fork)`. Rename the fork to tell the two sessions apart |
| Project and group | The same as the original session |
| Settings | Your global, project, and group [settings](configuration.md#project-group-and-session-settings), without the settings that you changed for the original session only |
| A turn that still runs | The turn as it is at the moment of the fork. The copy shows **Forked from this point.** The turn continues in the original session |

## Organize sessions into groups

A group collects sessions in one project. For example, put app releases in one group and bug triage
in another. Each group shows its name, color, and session count and can expand or collapse. The
group also limits which sessions can talk in [Council](council.md#groups-and-settings).

To create a group or move sessions, use these controls:

- In the desktop or phone app, open the project header's **⋮** menu and choose **New group**. Use
  the same menu to rename, recolor, or delete a group, or to file the sessions on that page. For one
  session, choose **Move to...** in its actions or drag the row onto the group header.
- In the terminal, press **G** on a project, **Groups**, or **Sessions** row in Projects. On a group
  row, use **R** to rename, **c** to change its color, **A** to archive, or **D** to delete it.
  Press **m** on a session to file it. For several sessions, mark them with **Space** and press
  **m** on the group row. Press **Ctrl+X s m** to move the open session.

When you delete a group, Vis asks whether to delete its sessions too. If you keep them, they return
to the project's ungrouped sessions.

## Rename, star, archive, or delete a session

Deletion is permanent. Vis asks for confirmation before it removes a project or deletes a group or
session.

Use the session actions in the app or the keys in Projects:

- In the desktop or phone app, open the session's actions and choose **Rename**, **Star**,
  **Archive**, or **Delete**.
- In the terminal, select the session in Projects. Use **d** for details, **R** to rename, **f** to
  star, **A** to archive, or **D** to delete. Press **v** to show archived sessions or **V** to show
  archived groups.

The apps and terminal share stars. Archived sessions stay out of the usual lists until you show
them.

## Manage sessions from the command line

`vis-agent sessions` reads sessions on this computer even if your terminal connects to a remote
gateway. Use a full session ID or any unambiguous prefix from `vis-agent sessions list`.

```bash
vis-agent sessions list                   # saved sessions and their ids
vis-agent sessions search "release notes" # search conversation text
vis-agent sessions show 3a7b2c1d          # one session's details and turns
vis-agent sessions delete 3a7b2c1d        # permanent
```

`vis-agent sessions fork` records a branch point in the same session, not a second session.
`vis-agent sessions show` lists that point. To make a separate copy,
[fork in the terminal or app](#fork-a-session).

## Export a session

Vis does not remove all private data from an export. Review the file before you share it. To remove
private details, follow
[Reporting a bug](reporting-bugs.md#sharing-a-transcript).

After the first turn, you can export one of these files:

- **HTML** opens as a self-contained page in a browser.
- **Markdown** records each turn, including tool calls.
- **Snapshot** saves a `.vissnap` file you can
  [import as a new session](#move-a-session-to-another-computer).

Use the controls for your app and choose a format:

- In the terminal, press **Ctrl+X s e**. For another session, select it in the switcher and press
  **Ctrl+X**, or press **e** on its row in **Projects**. Vis saves the file to **Vis Artifacts** in
  your downloads folder. Click the file name in the notice to open its folder.
- In the desktop or phone app, open the session's actions and choose **Export**. On desktop, Vis
  creates a folder in **Vis Artifacts** under downloads and opens it in your file manager. Click the
  path in the notice to show the file again. On a phone, Vis opens the share sheet.
- In a browser, the file goes to downloads.

If the desktop app or browser supports file sharing, Vis asks whether to keep or share the file.

### Export from the command line

```bash
vis-agent sessions export <SESSION-ID> [--md | --atif | --html PATH | --snapshot PATH]
```

### Markdown

Markdown is the default. The command prints the transcript to stdout:

```bash
vis-agent sessions export 3a7b2c1d > session.md
```

### ATIF JSON

Use `--atif` to read a session in another program. The command prints one ATIF v1.8 JSON document
with turns, tool calls, token counts, and subagent conversations:

```bash
vis-agent sessions export 3a7b2c1d --atif > session.json
```

The export lists attachment names, media types, and sizes. It leaves out file contents and
model-only attachments. Vis cuts long text after 20,000 characters.

Vis replaces known credential values with `[REDACTED]`. These include provider keys and tokens, the
gateway token, secret settings, and credentials from the environment, the project `.env` file, and
`environment:`.

Vis also redacts private keys, passwords in URLs, `Authorization` and `Cookie` header values, and
recognized API key and token formats. The same applies to Base64 text that contains those
credentials. Check the JSON for other private data before sharing it.

To read an ATIF trajectory in Vis, import the JSON file:

```bash
vis-agent sessions import session.json
```

Vis creates a session with the conversation and its subagent conversations. The import keeps tool
call records without running them. To move attachments and saved state,
[use a snapshot](#move-a-session-to-another-computer).

### HTML

`--html` writes a self-contained page with subagent conversations. Select a subagent row to open its
conversation. Use the path at the top to go back. Vis creates missing directories and adds `.html`
if the path has no extension:

```bash
vis-agent sessions export 3a7b2c1d --html report.html
```

## Move a session to another computer

Use a `.vissnap` snapshot instead of a transcript if you want to open the conversation as a new
session. [The Sessions API](sessions-api.md#save-and-restore-a-session-snapshot) lists what the
snapshot includes and leaves out.

The file contains the full conversation, tool output, and attachments. Vis applies the
[ATIF credential rules](#atif-json) to text, tool records, and text files, but binary files such as
images stay unchanged. Set secret settings again after import. Check the snapshot for other private
data before sharing it.

1. Write the snapshot on the first computer. Vis adds `.vissnap` if the path has no extension:

   ```bash
   vis-agent sessions export 3a7b2c1d --snapshot work.vissnap
   ```

2. Copy `work.vissnap` to the other computer.
3. On the other computer, go to the project folder and import the file:

   ```bash
   cd ~/code/shop
   vis-agent sessions import work.vissnap
   ```

4. Continue the session with the ID that the import prints:

   ```bash
   vis-agent tui --session-id <NEW-SESSION-ID>
   ```

You can also import the file from the terminal UI or an app:

- In the desktop app, phone app, or browser, open the actions of **Sessions** in a project. Choose
  **Import snapshot** and select the file. To import into a group, use that group's actions. Vis
  opens the new session.
- In the terminal, press **Ctrl+X s i** and type the file path. If the project has groups, choose
  its sessions or a group. In **Projects**, press **i** on a project or group row to import there.
  Vis opens the new session.

The command imports into the folder where you run it unless you use one of these options:

| Option | Effect |
|---|---|
| `--root DIR` | Use `DIR` as the project folder. |
| `--group ID` | Put the session in this session group. Without `--root`, use the project folder of the group. |
| `--key KEY` | Import only once. A second import with the same key prints the first session. |

The new computer uses its own permissions, not the snapshot's. The **Session snapshot limit**
setting defaults to 1 GiB. To move sessions from a program or check available limits, read
[Save and restore a session snapshot](sessions-api.md#save-and-restore-a-session-snapshot).

## See also

- To look up keys in the terminal, read [Keyboard shortcuts](keyboard-shortcuts.md).
- To control a session from another device, read [Connect an app](quickstart.md#connect-an-app).
- To ask another session for help or a review, read [Council](council.md).
- To remove private data before sharing an export, read [Reporting a bug](reporting-bugs.md).
- To find slash commands and Bash shortcuts you can queue, read
  [Project instructions](project-instructions.md).
- To manage sessions from a program, read [Sessions API](sessions-api.md).
