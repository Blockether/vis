# Siri and Shortcuts

Vis actions use the app's machines and sessions from Siri, Shortcuts, or the Action Button.

## Before you start

Install Vis on iOS 16 or later and pair a machine. In most actions, leave **Machine** blank to use
your primary machine.

## Talk to Vis from the Action Button

In **Settings > Action Button**, choose **Shortcut > Talk to Vis**. Press the button to open Vis and
start a voice conversation, then tap the microphone. Or say "Talk to Vis" to Siri.

Set **Session** to **New session**, **Last session**, or **Chosen session**.

## Ask Vis with Siri

Say "Ask Vis". Siri asks "What should Vis do?" and reads the final answer without opening Vis.

In Shortcuts, **Ask Vis** returns text for actions like **Create Note** or **Send Message**.
**Timeout (seconds)** defaults to 300.

## Get a structured answer

Set **Response schema** in **Ask Vis** to a JSON Schema, like `response_schema` in the
[Python SDK](python-sdk.md).

```json
{
  "type": "object",
  "properties": {
    "city": {"type": "string"},
    "temperature": {"type": "number"}
  },
  "required": ["city", "temperature"]
}
```

Vis asks the model to fix answers that fail validation. **Max corrections** defaults to 2 retries,
then the action raises an error if validation still fails. Use **Get Dictionary from Input** to pass
fields to a note, calendar event, or other action.

## Choose the session and the model

Set **Session** in **Ask Vis** or **Send Vis Request**.

| Session | Effect |
|---|---|
| New session | Creates a session. Default. |
| Last session | Uses the last session a Vis action used on this machine, or creates one. |
| Chosen session | Uses the session you pick in **Chosen session**. |

Set **Model** per request. Models have **Provider**, **Name**, **Label**, **Billing**, **Is
available**, and **Is default** fields.

| Action | Result |
|---|---|
| Get Vis Models | Models on the machine. **Only available** limits the list to signed-in providers. |
| Create Vis Session | A new session, with an optional model. |
| Find Vis Sessions | Sessions that match a search. |
| Get Vis Session Model | The model for the last or chosen session. |
| Set Vis Session Model | Changes the model for the last or chosen session. |

## Send now and wait later

**Send Vis Request** returns the turn right away. Run other actions, then pass the turn to **Wait
for Vis Answer** for the final text.

## Share text or a link

Run or say **Send to Vis** to open Vis with the text or link in the message field.

- [Sessions API](sessions-api.md)
- [Schedule a prompt](automations.md)
- [Manage sessions](sessions.md)
- [Set a default model](configuration.md)
