# Siri and Shortcuts

Vis adds iPhone actions that work with Siri, Shortcuts, and the Action Button. You can ask Vis
aloud, or pass its text or JSON answer to the next action. These actions use the same machines
and sessions as the Vis app.

## When to use

- **You want to start a voice conversation with one press.** [Assign Talk to Vis to the Action
  Button](#talk-to-vis-from-the-action-button).
- **You want an answer without opening the app.** [Ask Vis with Siri](#ask-vis-with-siri).
- **A shortcut must use the answer, for example to fill a note or a calendar event.** [Get a
  structured answer](#get-a-structured-answer) as JSON that matches your schema.
- **You want a specific model or session.** [Choose the session and the
  model](#choose-the-session-and-the-model).
- **A long task must not block the shortcut.** [Send now and wait later](#send-now-and-wait-later).

To control Vis from your own program, use the [Python SDK](python-sdk.md) or the [Sessions
API](sessions-api.md). To run a prompt on a schedule, use [Automations](automations.md).

## Before you start

1. Install Vis on an iPhone with iOS 16 or later.
2. Pair the app with at least one machine.

Most actions let you set **Machine**. Leave it empty to use your primary machine.

## Talk to Vis from the Action Button

1. Open **Action Button** in **Settings**.
2. Select **Shortcut**, then **Talk to Vis**.
3. Press the Action Button. **Talk to Vis** opens the Vis app and starts a voice conversation in the selected session.
4. Tap the microphone to speak.

Set **Session** to **New session**, **Last session**, or **Chosen session**. To run the same
shortcut hands-free, say "Talk to Vis" to Siri.

## Ask Vis with Siri

1. Say "Ask Vis". Siri asks "What should Vis do?".
2. Say your request. Siri reads the final answer when Vis finishes.

In Shortcuts, **Ask Vis** returns the final answer as text. Pass it to an action such as
**Create Note** or **Send Message**. The wait limit is 300 seconds by default. For a longer task,
change **Timeout (seconds)**.

## Get a structured answer

In **Ask Vis**, set **Response schema** to a JSON Schema. The parameter works like
`response_schema` in the [Python SDK](python-sdk.md). For example, ask for a city and temperature:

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

If the answer does not match, Vis asks the model to correct it. Set **Max corrections** to change
the retry limit from the default of 2. If no answer matches, the action stops with an error.
Use **Get Dictionary from Input** to read the fields in the result.

## Choose the session and the model

Set **Session** in **Ask Vis** or **Send Vis Request**:

| Session | Effect |
|---|---|
| New session | Creates a session for the request. Default. |
| Last session | Continues the last session used by a Vis action on this machine. Creates a session if there is none. |
| Chosen session | Continues the session in **Chosen session**. |

Set **Model** to choose a model for the request. Each model has **Provider**, **Name**, **Label**,
**Billing**, **Is available**, and **Is default** properties.

| Action | Result |
|---|---|
| Get Vis Models | Models on the machine. **Only available** limits the list to signed-in providers. |
| Create Vis Session | A new session, with an optional model. |
| Find Vis Sessions | Sessions that match a search. |
| Get Vis Session Model | The model for the last or chosen session. |
| Set Vis Session Model | Changes the model for the last or chosen session. |

## Send now and wait later

1. Add **Send Vis Request**. It returns the turn without waiting for the answer.
2. Run other actions while Vis works.
3. Pass the turn to **Wait for Vis Answer** to get the final answer as text.

## Share text or a link

Run **Send to Vis** from a shortcut or say "Send to Vis" to Siri. The action opens Vis and puts
the text or link in the message field.

## See also

- To control Vis from code, use the [Python SDK](python-sdk.md) or [Sessions API](sessions-api.md).
- To run a prompt on a schedule, read [Automations](automations.md).
- To continue or organize sessions created by actions, read [Sessions](sessions.md).
- To sign in to a provider and set a default model, read [Configuration](configuration.md).
