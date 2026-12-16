# Vis Companion — release notes

What each TestFlight build changed. Edit before uploading; the release script never rewrites an existing entry.

## 1.8.0 (12595) — 2026-12-16
<!-- commit: 57e2d468f6872f1cbd792fbc714d39e672e9327f -->

- The Prompt audit title and close button now use the same readable color on a panel background.
- Phones show a single header row without sender status, left-aligned text and no outline rail.
- Opening a picture from a message or draft hides the keyboard.
- Language tools use format to write files and check to report issues.
- Open installed session apps from Companion before they have a live view.
- The model chip now shows the model a session without a pinned model really uses, also after a model runs out of quota.
- Changing a dropdown value no longer shifts the text beside it in Settings.
- On narrow screens the message rail stays faintly visible and brightens when you scroll or tap it.
- If a queued message cannot open for editing, the reason appears beside it.
- Rotating an iPhone no longer leaves the header offscreen and a blank space below the composer.
- Live voice in Companion detects speech independently of the device language and keeps words repeated across recording windows.
- Dictation now corrects its live preview using longer stretches of speech before adding words to your draft.
- Context metrics now distinguish estimates from measurements after folds, count images and include emergency summary costs in session totals.
- On iOS and Android, swipe left on the session title for older sessions or right for newer ones.
- Arrow keys move between rows of chips, and deleting selected images removes them from the outgoing message.
- Moving, selecting, pasting and deleting next to chips no longer adds stray line breaks or moves the cursor to the end.
- Keep spaces typed before a leading paste or image chip on the same line.
- TestFlight now shows user-facing changes instead of commit titles and version numbers.
- Companion now shows a player for MP4, M4V and MOV files attached without a specific media type.

## 1.7.1 (12511) — 2026-12-15
<!-- commit: 1cdaa6e896f36d57d26447a618ebb1189a3b4b28 -->

- Edit a queued message, its pictures and pasted text without losing your draft or changing the queue order.
- Tap a paste or picture in the queue to open it. Tap the right chevron to resume a paused queue.
- Tap a Council sender to open their session. Their status appears beside their name.
- Choose a model preset or set your own model order in Settings.
- Watch dictated phrases appear in your draft while you speak.
- In Live Speech, listen for a tone when your words are accepted and another before the reply.
- Play WAV recordings in chat and check the waveform and duration before playback.
- Crop or draw on a picture in chat and attach a copy to your next message.
- Check that the leader’s latest note stays visible on the team timeline.

## 1.5.0 (12359) — 2026-12-12
<!-- commit: a15b0a68632e14fd6fb120e077ea76f18f194c24 -->

- Find text in your messages and replies and jump to a match.
- Images appear where you paste them in the message.
- Expand Raw execution to see reasoning and tool calls.
- Live groups stay under the project heading as you scroll.
- Reload one chat without interrupting other chats.

## 1.1.0 (11848) — 2026-12-08
<!-- commit: 239bb1d18511b625ec1f799d6b249d9a00ccc7f5 -->

- Open a saved conversation with both code and thinking. Check that the transcript shows both and keeps each code result with its step.
- Switch models and check the provider name beside the active model.
- Check message alignment in light and dark themes.

## 0.2.53 (7852) — 2026-10-20
<!-- commit: 3c679ff3027d07fdd47c2ea80c69fb754dec1486 -->

- Reserve the keyboard band only while a field shows
- Release the iOS audio session when dictation ends
- Stream text spans and compact Activity receipts
- Keep the machine focus ring inside its segment
- Show machines as a segmented switch
- Count unread news and show its age on machine tabs
- Name the cause and route of a failed call (#401 #402 #403)
- Open session images named by a host path in prose
- Render Markdown and CSV entries of a ZIP archive
- Align ZIP entry sizes to the row edge
- Support ZIP archives end to end
- Keep repeated vis-agent web launches on one machine (#397)
- Poll machines outside the fleet stream every 5s
- Connect vis-agent web browsers to their gateway (#397)
- V0.2.53
- Create a project folder from the location field
- One location field in the project folder sheet
- V0.2.52
- Share a document blob that Node can read
- Wait for the share outcome text
