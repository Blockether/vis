# Keyboard shortcuts

The Vis terminal app uses **Ctrl+X** shortcuts, also called keybindings, for most commands. Press **Ctrl+X h** to see the
common ones. The [desktop and phone app](#in-the-desktop-or-phone-app) uses the same keys for the
commands it supports.

## When to use

- **Shift+Enter sends your message and does not start a new line.** Read
  [New lines in your terminal](#new-lines-in-your-terminal).
- **You want a command but do not know its key.** Press **Ctrl+X p** and type part of its name, or
  find it in [Run a command](#run-a-command).
- **You want to read an earlier part of a long session.** Read
  [Move through a session](#move-through-a-session).
- **You do not know which area gets your keys, or you want to go to Projects.** Read
  [Move between areas](#move-between-areas).
- **You want to fork a session, go back to an earlier turn, or move a session to a group.** Use
  the keys in [Sessions](#sessions) and [In Projects](#in-projects).
- **You want to dictate a message, or voice recording fails.** Read
  [Use voice input](#use-voice-input).
- **You want to see the pictures of a message larger.** Read [View pictures](#view-pictures).
- **You want to use an app, such as a review, a form, or a game.** Read [Use an app](#use-an-app).
- **An extension added a key, or a key does something new.** Read
  [Keys from extensions](#keys-from-extensions).
- **You want to send an earlier message again, or run a command by key, in the desktop or phone
  app.** Read [In the desktop or phone app](#in-the-desktop-or-phone-app).
- **You want to know what a cancel or a quit does to your queued messages.** Read
  [Control a running session](sessions.md#control-a-running-session).
- **You want to stop one Task with the keyboard.** Read
  [Use Background in the terminal](#use-background-in-the-terminal).

## Send a message or start a new line

| Keys | What they do |
|---|---|
| Enter | Send the message, or queue it while Vis works |
| Shift+Enter or Alt+Enter | Start a new line |

### New lines in your terminal

Shift+Enter works without setup in Ghostty, kitty, iTerm2, WezTerm, Alacritty, foot, xterm, Konsole,
and Windows Terminal, including WSL. In Windows Terminal, Alt+Enter switches to full screen.

Use the key or setting for your terminal:

- **GNOME Terminal and other VTE-based terminals.** Shift+Enter sends Enter. Use Alt+Enter instead.
- **Terminal on macOS.** Turn on **Use Option as Meta key** under **Settings** > **Profiles** >
  **Keyboard**. Use Option+Enter.
- **tmux.** Add `set -g extended-keys on` to `~/.tmux.conf`.
- **Windows Terminal over SSH.** If you use `ssh` to reach the computer that runs Vis, open **Settings** and select
  **Open JSON file**. Add this entry to `actions`:

  ```json
  { "command": { "action": "sendInput", "input": "\u001b[13;2u" }, "keys": "shift+enter" }
  ```

## Run a command

Press **Ctrl+X** to see the command groups. Press a group key to see its commands, then press a
command key. For example, after **Ctrl+X**, press **s** for sessions and **n** for a new session.
Vis hides some commands until you can use them. For example, the fork commands need a turn.

If you know the name but not the key, press **Ctrl+X p** and type part of the name.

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

To close the group list without a command, press **Esc** or **Ctrl+G**.

### Keys from extensions

Extensions can add keys to existing groups or to **Ctrl+X e**. For example, **Ctrl+X e r** can open
a `Release` group, where the next key runs a release command. **Ctrl+X h** also lists the added keys.

An extension key can run a chat command without changing your draft. If the key calls an extension
function instead, Vis shows the result as a notice and adds no message to the transcript.

An extension can also move a command by its verb ID. The old key stops working, but the command
stays in the palette. Within a group, an extension cannot bind **g** or a digit. If two keys
conflict, Vis keeps the first and shows one notice.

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

Press **Ctrl+X q e** to edit the queue. The line under the queue shows the keys. Press **Esc** to
return to the prompt, or press any key outside the list to return and run its usual action.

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

The footer's thinking label and **Thinking Summary** in the command palette also toggle the
summary. Vis shows these controls only for models that support them. Turning off the summary hides
the thinking text without changing how Claude thinks.

With **Simplified thinking modes** on, **Ctrl+X m r** cycles through quick, balanced, and deep.
For models that offer exact thinking levels, turn off **Simplified thinking modes** at the top of
**Settings**. Then press **Ctrl+X m r** to list those levels. Other models still use the simplified
levels. You can click the footer's reasoning label instead of pressing the shortcut.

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

Each picture in a message has a row with its name, type, size, and an **Open externally** button.
If your terminal supports previews, click the preview to enlarge a picture. kitty, Ghostty,
WezTerm, Warp, and iTerm2 show previews. Other terminals show the same table without previews.

Press **Ctrl+X a v** to open the session's pictures in a viewer that fills most of the window.
If your terminal does not support pictures, use **Ctrl+X a o** or **Open externally** to open
the picture in your computer's picture app.

Turn the mouse wheel to zoom at the pointer. The header shows the zoom, such as `250%`.
Drag a zoomed picture or move it with the arrow keys.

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

An app is a screen that Vis or an extension attaches to a session. A review app, for example,
lets you draft comments on lines and in threads, then send them together.

Click the app's row in the transcript. With the keyboard, press **Ctrl+X a i**, select the app,
and press Enter.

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

An app can define keys, such as arrow keys in a game. The row above the status line lists each
key and its label. When you press an app key, the status line shows its label. A check mark appears
when the app has an answer. App keys stop working when the app closes.

If an app key takes over a standard key, press **Ctrl+X** first to use the standard action. The
status line shows that shortcut for each action the app overrides. For example, `C-x s` means
**Ctrl+X s** still sends the app.

If the app defines no keys, the terminal assigns digits to tabs and letters from button labels to
the other buttons. The hint bar lists these keys and labels. The open tab has a `•` marker.
Unavailable buttons keep their rows.

When the gateway saves a draft after Ctrl+S, the app shows `Saved · state N`. After s, the app
shows `Sent` and the receipt ID. A closed or archived app is read-only. You can view it, but you
cannot change or send it. Enter and s show `Closed: read only`.
To build an app, read [Live views](live-views.md#apps).

## Use voice input

Connect a microphone before you start Vis. On macOS, grant microphone access to your terminal or
Vis when macOS asks. Press **Ctrl+X v v** to record, then press it again to add the transcript to
your message.

Vis tries the system audio input first. If capture fails on macOS, Vis looks for SoX and FFmpeg on `PATH`, in
`/opt/homebrew/bin`, and in `/usr/local/bin`. If you have neither recorder, install SoX:

```bash
brew install sox
```

Or run `brew install ffmpeg`. On Linux, Vis falls back to `pw-record` or `parec`. WSL2 requires a
WSLg audio server that Vis can reach.

To list the devices and recorder paths Vis finds, run:

```bash
vis-agent tui --check-audio
```

The check does not capture audio or test microphone access. If capture still fails on macOS with
a recorder installed, check **System Settings > Sound > Input**. If macOS denies access, grant it
under **Privacy & Security > Microphone**. Restart the terminal app if you connect or select a
different microphone.

## Cancel or quit

| Keys | What they do |
|---|---|
| Esc or Ctrl+G | Cancel the running turn, close a dialog, or clear your draft |
| Ctrl+C | Clear your draft, cancel the running turn, or quit Vis |

For what each key does to the turn and queue, read [Control a running session](sessions.md#control-a-running-session).

## Use Background in the terminal

Press **Ctrl+X b b** to open **Background** in a terminal at least 40 columns wide. The footer
shows how many items are active. Hiding the list leaves them running.

| Keys | What they do |
|---|---|
| Up or Down | Select the previous or next item |
| `x` | Request a stop of the selected item |
| Enter | Open the live view of the selected item, if it has one |
| Ctrl+X b s | Ask to stop all items and the running subagents |
| Enter, after Ctrl+X b s | Stop all of them |
| Esc | Hide the list, or keep the items after Ctrl+X b s |
| Ctrl+X b b | Hide the list |

For the mouse controls and the desktop or phone app, read
[Find and cancel a Task](sessions.md#find-and-cancel-a-task).

## Move through a session

| Keys | What they do |
|---|---|
| Alt+>, Ctrl+X b j, Ctrl+L, or Ctrl+End | Jump to the latest message |
| Alt+< | Jump to the start of the session |
| Ctrl+V or Page Down | Scroll down one screen |
| Alt+V or Page Up | Scroll up one screen |
| Ctrl+X Tab or Ctrl+X Shift+Tab | Fold or unfold every block that folds, such as thinking and tool calls |
| Ctrl+X b z | Label every fold. Then press the letter of a label to fold or unfold it |

Click **↓ messages** when it appears to jump to the latest message.

On macOS, press Option for Alt. Some terminals need a setting for Option to work as Alt. For
example, Terminal needs **Use Option as Meta key**.

## Move between areas

Press **Ctrl+O** to cycle through Projects, the chat, and the side panel. Only the active area
gets your keys. The others look dim. If only the chat is open, Ctrl+O does nothing.

## In Projects

Press **Ctrl+X b w** to open **Projects**. The keys act on the selected row when **Projects** has
the focus. Open the sidebar menu with **?** or **Ctrl+H** to run any entry on that row. The menu
is the same on every row. For mouse controls, read [In the terminal](sessions.md#in-the-terminal).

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

To copy, select text in your terminal. Use your terminal's paste key to paste.

## In the desktop or phone app

Companion uses these message keys on a computer or a tablet with a keyboard.

| Keys | What they do |
|---|---|
| Enter | Send the message |
| Shift+Enter | Start a new line |
| Up | Show your previous message in this session. Press again to go further back |
| Down | Go forward to a newer message, and then back to the text that you typed |

Up recalls history at the first line of your draft. Down goes forward in history at the last
line. Elsewhere, the arrows move the cursor. The app keeps your 20 newest messages, including
`/goal` but excluding other commands such as `/reload` and messages from Council.

On a phone without a keyboard, use Return for a new line and the send button to send.

Press **Ctrl+X**, even in the message box, to see the next keys at the bottom of the window.

| Keys | What they do |
|---|---|
| Ctrl+X p | Open the command palette. Type part of a command name, then press Enter |
| Ctrl+X h | Show all keys. A key that the app cannot use now is dimmed |
| Ctrl+X s s | Search your sessions |
| Esc or Ctrl+G | Cancel the keys that you started |
| / | Search your sessions when the cursor is not in a text field |

The app offers only commands you can run now. For example, **Ctrl+X a a** needs an open message
box. Companion does not have the terminal's group, session metrics, or picture commands. If
text is selected in a field, **Ctrl+X** cuts it instead of starting a shortcut.

Click or tap a picture to enlarge it. To switch between pictures in the same message on a phone,
swipe left or right.

| Keys | What they do |
|---|---|
| Left or Right | Show the previous or next picture |
| Esc | Close the picture viewer |

## See also

- To manage sessions and their queues, read [Sessions](sessions.md).
- To send your first task in a terminal, follow the [Quickstart](quickstart.md#in-the-terminal).
- To report a shortcut that fails, read [Reporting a bug](reporting-bugs.md).
