# Keyboard shortcuts

Most Vis terminal commands start with **Ctrl+X**. Press **Ctrl+X h** to show common keybindings.
[Companion](#in-the-desktop-or-phone-app) shares shortcuts for commands it supports.

## Send a message or start a new line

| Keys | What they do |
|---|---|
| Enter | Send the message, or queue it while Vis works |
| Shift+Enter or Alt+Enter | Start a new line |

### New lines in your terminal

| Terminal | New lines |
|---|---|
| Ghostty, kitty, iTerm2, WezTerm, Alacritty, foot, xterm, Konsole, and Windows Terminal (including WSL) | Shift+Enter works out of the box. In Windows Terminal, Alt+Enter toggles full screen. |
| GNOME Terminal and other VTE terminals | Shift+Enter acts like Enter. Use Alt+Enter for a new line. |
| Terminal on macOS | Under **Settings > Profiles > Keyboard**, turn on **Use Option as Meta key**. Use Option+Enter. |
| tmux | Add `set -g extended-keys on` to `~/.tmux.conf`. |

- **Windows Terminal over SSH.** If you connect with `ssh`, add this entry to `actions` in
  **Settings > Open JSON file**.

  ```json
  { "command": { "action": "sendInput", "input": "\u001b[13;2u" }, "keys": "shift+enter" }
  ```

## Run a command

Press **Ctrl+X**, a group key, then a command key. For example, **Ctrl+X s n** starts a session.
**Ctrl+X p** searches commands by name. Vis hides unavailable commands. Forking needs a turn.

| Keys | Group or command |
|---|---|
| Ctrl+X s | Sessions: new, switch, delete, archive, fork, group, export, and metrics |
| Ctrl+X g | Session group: new, rename, colour, settings, archive, and delete |
| Ctrl+X m | Models and answers: model, thinking level, answer length, and providers |
| Ctrl+X b | View: search, jump, folds, zen mode, side panel, **Projects**, and agent details |
| Ctrl+X a | Attachments: attach a file, review attachments, view pictures, and play recordings |
| Ctrl+X v | Voice: recording and voice conversation |
| Ctrl+X q | Queue: send or edit queued messages |
| Ctrl+X t | Agents: open a subagent, list the subagents, or go back to the parent session. This group appears only when it can act |
| Ctrl+X e | Keys from extensions. This group appears only when an extension adds a key |
| Ctrl+X p | Open the command palette with every command, then type to filter |
| Ctrl+X h | Show or hide the keyboard shortcuts |

Close the groups with **Esc** or **Ctrl+G**.

### Keys from extensions

Extensions can add keys to existing groups or **Ctrl+X e**. For example, **Ctrl+X e r** can open a
`Release` group for release commands. **Ctrl+X h** lists added keys.

Extension keys leave your draft intact. Function results appear as notices outside the transcript.
Use a verb ID to replace a command’s key. The palette keeps the command.

Groups reserve **g** and digits. If keys conflict, the first binding wins and Vis shows one notice.

| Verb id | Default key | What it does |
|---|---|---|
| `new-session` | Ctrl+X s n | Start a new session |
| `show-sessions` | Ctrl+X s s | Switch to another session |
| `delete-session` | Ctrl+X s d | Delete this session |
| `archive-session` | Ctrl+X s a | Archive or restore this session |
| `session-metrics` | Ctrl+X s u | Show session metrics |
| `export-session` | Ctrl+X s e | Export this session to a file |
| `import-session` | Ctrl+X s i | Import a snapshot as a new session |
| `queue-send-all-now` | Ctrl+X q s | Send the queued messages now |
| `queue-edit` | Ctrl+X q e | Edit, send, remove, or merge queued messages |
| `toggle-agent-dock` | Ctrl+X b a | Show or hide the agent team details |
| `toggle-agent-timeline` | Ctrl+X b l | Show the agent timeline or the agent table |
| `background-tasks` | Ctrl+X b b | Show or hide the work that runs in the background |
| `background-stop-all` | Ctrl+X b s | Stop all background work and the subagents |
| `agent-team` | Ctrl+X t t | List the subagents, then open one |
| `agent-parent` | Ctrl+X t b | Open the session that started this subagent |
| `fork-session` | Ctrl+X s f | Fork this session |
| `fork-at-turn` | Ctrl+X s t | Fork from an earlier turn |
| `switch-project` | Ctrl+X b w | Open **Projects** |
| `session-group` | Ctrl+X s m | Move this session to a group |
| `group-new` | Ctrl+X g n | Create a group in this session's project |
| `group-rename` | Ctrl+X g r | Rename this session's group |
| `group-recolour` | Ctrl+X g c | Change the colour for this session's group |
| `group-settings` | Ctrl+X g s | Open the settings for this session's group |
| `group-archive` | Ctrl+X g a | Archive or restore this session's group |
| `group-delete` | Ctrl+X g d | Delete this session's group |
| `cycle-model` | Ctrl+X m m | Use the next model |
| `pick-model` | Ctrl+X m c | Choose a model |
| `pick-reasoning` | Ctrl+X m r | Choose the reasoning level |
| `cycle-codex-speed` | Ctrl+X m f | Choose the next OpenAI Codex speed |
| `cycle-verbosity` | Ctrl+X m l | Change the answer length |
| `toggle-thinking-summary` | Ctrl+X m t | Show or hide the thinking summary |
| `search-open` | Ctrl+X b f | Search the conversation |
| `recenter` | Ctrl+X b j | Jump to the bottom |
| `live-panel` | Ctrl+X b p | Show or hide the side panel |
| `toggle-detail-labels` | Ctrl+X b z | Show or hide the fold labels |
| `toggle-zen-mode` | Ctrl+X b Z (Shift+Z) | Show or hide the header and the footer |
| `toggle-help` | Ctrl+X h | Show or hide the keyboard shortcuts |
| `pick-file` | Ctrl+X a a | Attach a file |
| `focus-attachments` | Ctrl+X a i | Open the attachments and apps |
| `view-images` | Ctrl+X a v | View the pictures |
| `open-newest-image` | Ctrl+X a o | Open the newest picture |
| `play-recording` | Ctrl+X a p | Play or stop a recording |
| `toggle-voice-recording` | Ctrl+X v v | Start or stop voice input |
| `toggle-voice-conversation` | Ctrl+X v c | Start or stop a voice conversation |
| `providers` | Ctrl+X m p | Open the providers |

### Sessions

| Keys | What they do |
|---|---|
| Ctrl+X s n | Start a new session |
| Ctrl+X s s | Switch to another session. In the list, **Ctrl+A** shows only archived sessions. Press it again to show the others |
| Ctrl+X s d, Ctrl+X s Delete, or Ctrl+X s Backspace | Delete this session permanently. Vis asks you to confirm first |
| Ctrl+X s a | Archive this session, or restore it if it is archived. You cannot archive a session while it works |
| Ctrl+X b w | Open **Projects**, the list of saved sessions |
| Ctrl+X s f | Fork this session. The new session has a copy of the whole conversation |
| Ctrl+X s t | Fork from an earlier turn. Choose the last turn that the new session keeps |
| Ctrl+X s m | Move this session to a group |
| Ctrl+X g n, r, c, s, a, or d | Create a group. Or rename, colour, open the settings of, archive, or delete this session's group. A group command appears only when this session is in a group |
| Ctrl+X s u | Show the session metrics: context health, totals, and cache |
| Ctrl+X s e | Export this session as HTML, Markdown, or a snapshot. Vis saves the file in **Vis Artifacts** in your downloads folder |
| Ctrl+X s i | Import a `.vissnap` snapshot as a new session. Type the path of the file. If the project has groups, choose its sessions or one group |
| Ctrl+X q s | Send the queued messages now. The running turn reads them at its next step |
| Ctrl+X q 1 to 9 | Send that queued message at the next step. Press again to keep it for the end of the turn |
| Ctrl+X q e | Select queued messages to edit, send, remove, or merge them. Read [Queued messages](#queued-messages) |
| Ctrl+X b a | Show or hide the agent team table under the one-line **Agents** summary. A click on the summary does the same |
| Ctrl+X t 1 to 9 | Open the subagent with that number. The **#** column of the agent team table shows the numbers |
| Ctrl+X t t | List the subagents in this session, then open one. A click on a row of the agent team table also opens that subagent |
| Ctrl+X t b | In a subagent session, go back to the session that started the subagent |

### Queued messages

**Ctrl+X q e** opens the editor and shows its keys. An unlisted key returns to the prompt and runs
its usual action.

| Keys | What they do |
|---|---|
| Up, Down, or 1 to 9 | Select a queued message |
| Space | Mark or unmark the selected message |
| Enter | Put the marked messages, or the selected one, back in the prompt below your draft. Vis merges them oldest first |
| s | Send the marked messages, or the selected one, at the next step of the running turn |
| l | Keep the marked messages, or the selected one, for the end of the turn |
| Delete or Backspace | Remove the marked messages, or the selected one, from the queue |
| u | Put the removed messages back at the end of the queue. This key works for 8 seconds |
| Esc | Return to the prompt |

### Models and answers

| Keys | What they do |
|---|---|
| Ctrl+X m p | Open **Providers** to add a provider and sign in |
| Ctrl+X m c | Choose a model from a list that you can search |
| Ctrl+X m m | Switch to the next model |
| Ctrl+X m r | Change the thinking level |
| Ctrl+X m l | Change the answer length |
| Ctrl+X m f | Turn fast mode on or off for OpenAI Codex models |
| Ctrl+X m t | Show or hide the thinking summary for Claude models |

Click the thinking label or choose **Thinking Summary** in the palette on supported models. Hiding
the summary keeps Claude's thinking settings.

**Ctrl+X m r** or the footer's reasoning label cycles quick, balanced, and deep with **Simplified
thinking modes** on. Turn it off at the top of **Settings** to list exact levels on supported
models. Other models keep the simplified levels.

### Files, voice and search

| Keys | What they do |
|---|---|
| Ctrl+X b f | Search in the session |
| Ctrl+X a a | Attach a file |
| Ctrl+X a i | Review your attached files, the files that this session produced, and its apps. Enter opens the selected app |
| Ctrl+X a v | Show the pictures in this session one at a time. Only terminals that show pictures have this key. Read [View pictures](#view-pictures) |
| Ctrl+X a o | Open the newest picture in this session in the picture app of your computer |
| Ctrl+X a p | Play a recording in this session, or stop the recording that plays. With more than one recording, choose one from the list. The status line shows the time. A file that is not WAV or AIFF needs `ffmpeg` |
| Ctrl+X v v | Start or stop a voice recording |
| Ctrl+X v c | Turn voice conversation on or off. Vis reads each answer aloud, and sends each recording when its transcript is ready |
| Ctrl+X b p | Show the live view panel at the side, or move the focus to it. In the panel, Up and Down select a view, Left folds it, and Right unfolds it. Tab shows the next extension, and Esc closes the panel |

## View pictures

Picture rows show name, type, size, and **Open externally**. In kitty, Ghostty, WezTerm, Warp, and
iTerm2, click a preview to enlarge it.

**Ctrl+X a v** opens a large viewer. Without terminal image support, use **Ctrl+X a o** or **Open
externally**. Scroll to zoom at the pointer. The header shows the zoom, such as `250%`. Drag or use
arrows to pan.

| Keys | What they do |
|---|---|
| Left or Up | Show the previous picture. On a zoomed picture, move it |
| Right or Down | Show the next picture. On a zoomed picture, move it |
| PgUp or PgDn | Show the previous or next picture |
| Home or End | Show the first or last picture |
| 1 to 9 | Show the picture with that number |
| + or - | Zoom in or out |
| 0 | Show the whole picture |
| Enter or o | Open the picture in the picture app of your computer |
| Esc or q | Close the picture viewer |

## Use an app

Vis or an extension can attach an app to a session. A review app sends line and thread comments
together. Click its transcript row or select it with **Ctrl+X a i**, then Enter.

| Keys | What they do |
|---|---|
| Up or Down | Select the previous or next row. PgUp, PgDn, Home, and End move further |
| Left or Right | Fold or unfold the selected file or group |
| < or > | Scroll long lines to the side |
| Enter | Press the selected button, card, or table row. On a field, edit its value. On a line, write a comment. On a file row, fold or unfold the file |
| Ctrl+S | In the comment editor, save the comment as a draft |
| s | Send every saved draft and the values of the fields |
| r | Load the app again |
| Esc | In the comment editor, cancel the comment. In other places, close the app |

### Keys of an app

An app's keys and labels appear above the status line while it's open. Pressing one shows its label.
A check mark means an answer arrived.

Prefix an overridden key with **Ctrl+X** to use the standard action. The status line shows the
shortcut, such as `C-x s` to send.

Without custom keys, Vis uses digits for tabs and letters from button labels. The hint bar lists
them. `•` marks the open tab. Unavailable buttons stay visible.

**Ctrl+S** shows `Saved · state N` after saving. **s** shows `Sent` with a receipt ID. Closed or
archived apps are read-only. Enter and **s** show `Closed: read only`.

[Build an app](live-views.md#apps)

## Use voice input

Connect a microphone before starting Vis. On macOS, grant microphone access to Vis or your terminal.
Press **Ctrl+X v v** to record. Press it again to add the transcript to your draft.

Vis tries system capture first.

| Platform | Fallback or fix |
|---|---|
| macOS | Vis looks for SoX and FFmpeg on `PATH`, in `/opt/homebrew/bin`, and in `/usr/local/bin`. Install one with the command below or `brew install ffmpeg`. |
| Linux | Vis tries `pw-record` or `parec`. |
| WSL2 | Vis needs a reachable WSLg audio server. |

```bash
brew install sox
```

List detected devices and recorder paths.

```bash
vis-agent tui --check-audio
```

The check lists devices and paths only. If capture still fails on macOS, check **System Settings >
Sound > Input** and grant access under **Privacy & Security > Microphone**. Restart the terminal
after changing microphones.

## Cancel or quit

| Keys | What they do |
|---|---|
| Esc or Ctrl+G | Cancel the running turn, close a dialog, or clear your draft |
| Ctrl+C | Clear your draft, cancel the running turn, or quit Vis |

[Turn and queue behavior](sessions.md#control-a-running-session)

## Use Background in the terminal

**Ctrl+X b b** opens **Background** at 40 columns or wider. The footer counts active items. Hiding
the list leaves them running.

| Keys | What they do |
|---|---|
| Up or Down | Select the previous or next item |
| `x` | Request a stop of the selected item |
| Enter | Open the live view of the selected item, if it has one |
| Ctrl+X b s | Ask to stop all items and the running subagents |
| Enter, after Ctrl+X b s | Stop all of them |
| Esc | Hide the list, or keep the items after Ctrl+X b s |
| Ctrl+X b b | Hide the list |

[Mouse and Companion controls](sessions.md#find-and-cancel-a-task)

## Move through a session

| Keys | What they do |
|---|---|
| Alt+>, Ctrl+X b j, Ctrl+L, or Ctrl+End | Jump to the latest message |
| Alt+< | Jump to the start of the session |
| Ctrl+V or Page Down | Scroll down one screen |
| Alt+V or Page Up | Scroll up one screen |
| Ctrl+X Tab or Ctrl+X Shift+Tab | Fold or unfold every block that folds, such as thinking and tool calls |
| Ctrl+X b z | Label every fold. Then press the letter of a label to fold or unfold it |

Click **↓ messages** to jump to the latest message. On macOS, Alt is Option. Terminal needs **Use
Option as Meta key**.

## Move between areas

**Ctrl+O** cycles through Projects, chat, and the side panel. Dimmed areas ignore keys. With only
chat open, focus stays there.

## In Projects

Open **Projects** with **Ctrl+X b w**. Keys act on its selected row when focused. **?** or
**Ctrl+H** opens the same sidebar menu on any row. [Mouse controls](sessions.md#in-the-terminal).

| Keys | What they do |
|---|---|
| Up or Down, Ctrl+P or Ctrl+N | Move between rows |
| Left or Right | Fold or unfold the row |
| Enter | Open the row |
| ? or Ctrl+H | Open the sidebar menu |
| n | Start a session here |
| G (Shift+G) | Create a group |
| a | Add a project |
| p | Use the project. Open its current view, a saved session, or a new one |
| F (Shift+F) | Change the folder of the project |
| + | Add a group, session, or project here |
| Space | Select or clear a session |
| m or u | Move sessions to a group, or take them out of it |
| f | Star or unstar a session |
| e | Export a session to a file |
| i | Import a session from a snapshot into the project or the group of the row |
| R (Shift+R) | Rename the row |
| A (Shift+A) | Archive or restore the row |
| v | Show or hide the archived sessions of the project |
| V (Shift+V) | Show or hide the archived groups of the project |
| N, S, H, or X (Shift) | On a session in a group: rename, open the settings of, archive, or delete its group |
| D (Shift+D) | Delete the row. Vis asks you to confirm first |
| / | Search sessions |
| Esc or Tab | Return to the chat |
| Ctrl+O | Go to the next area |

## Edit your message

| Keys | What they do |
|---|---|
| Ctrl+A | Go to the start of the line |
| Ctrl+E | Go to the end of the line |
| Ctrl+B | Move back one character |
| Ctrl+F | Move forward one character |
| Ctrl+P | Go to the previous line |
| Ctrl+N | Go to the next line |
| Alt+Left or Alt+Right | Move one word back or forward, where your terminal supports it |
| Up or Down | Move the cursor up or down, or step through earlier messages |
| Ctrl+T | Swap the two characters next to the cursor |
| Ctrl+K | Delete to the end of the line |
| Ctrl+U | Delete to the start of the line |
| Ctrl+W | Delete the word before the cursor |
| Ctrl+D | Delete the character after the cursor |

Select text to copy. Paste with your terminal’s paste key.

## In the desktop or phone app

Companion supports these keys on computers and tablets with a keyboard.

| Keys | What they do |
|---|---|
| Enter | Send the message |
| Shift+Enter | Start a new line |
| Up | Show your previous message in this session. Press again to go further back |
| Down | Go forward to a newer message, and then back to the text that you typed |

Up recalls history from the first line and Down from the last. Elsewhere they move the cursor.
History keeps 20 messages, including `/goal`. It skips other commands like `/reload` and Council
messages.

On a phone, Return adds a line and the send button sends. **Ctrl+X** lists keys at the bottom, even
in the message box.

| Keys | What they do |
|---|---|
| Ctrl+X p | Open the command palette. Type part of a command name, then press Enter |
| Ctrl+X h | Show all keys. A key that the app cannot use now is dimmed |
| Ctrl+X s s | Search your sessions |
| Esc or Ctrl+G | Cancel the keys that you started |
| / | Search your sessions when the cursor is not in a text field |

Commands appear when available. **Ctrl+X a a** needs an open message box. Companion lacks group,
session metrics, and picture commands. With text selected in a field, **Ctrl+X** cuts it.

Click or tap a picture to enlarge it. Swipe left or right on a phone to browse pictures in the same
message.

| Keys | What they do |
|---|---|
| Left or Right | Show the previous or next picture |
| Esc | Close the picture viewer |

- [Manage sessions and their queues](sessions.md)
- [Send your first task in a terminal](quickstart.md#in-the-terminal)
- [Report a shortcut that fails](reporting-bugs.md)
