# Decision models

Ask a local Liquid AI model to classify text, images or audio. Send a task or a set of questions to `POST /v1/systemone`. Vis returns scores, not generated text. A request never runs a tool, routes a message or interrupts work.

## Install on the gateway

Install the shared libraries from [llama.cpp 1.1.1](https://github.com/ggml-org/llama.cpp/tree/1579b0254) together with their GGML backends. Set `VIS_D1_LIB_DIR` to the absolute path of the directory containing `libllama` and `libmtmd` before starting Vis. Without it, Vis looks in `inference/` next to the executable, then in the Homebrew `llama.cpp` library directory on macOS. Vis runs D1 in process. You do not need a model server.

Read the [LFM Open License](https://huggingface.co/LiquidAI/d1-omni-600M-GGUF/blob/main/LICENSE) before downloading. Commercial terms include an annual revenue threshold of USD 10 million. Pick one model or download both:

```sh
vis decisions models download --model d1-omni-600M
vis decisions models download --model d1-3B
vis decisions models status
```

| Model | Input | Download including projector |
| --- | --- | ---: |
| `d1-omni-600M` (default) | Text, JSON, JPEG, PNG, WAV | 670 MB |
| `d1-3B` | Text, JSON, JPEG, PNG | 3.46 GB |

Vis verifies both Q8_0 files and stores them under `<vis-home>/models/decisions`. Set `VIS_DECISION_MODELS_DIR` for both the download and the gateway to use another directory. `GET /v1/decisions/models` lists installed models and their load state. Switching models unloads the previous one.

## Call a task

Send this JSON to `POST /v1/systemone` on the gateway:

```json
{
  "state": "My payment went through twice.",
  "task": "routing",
  "criteria": ["billing", "technical support"]
}
```

Read `answers.routing.choice`. The key under `answers` is the task name.

| `task` | Result |
| --- | --- |
| `intent` | Choice of question, action request, feedback or other |
| `routing` | Choice from the destinations in `criteria` |
| `tool_selection` | Choice from the tool names in `criteria` |
| `relevance` | Score from 0 to 4 for how well the content addresses the query |
| `interruption` | Probability that the new input warrants an interruption |
| `completion` | Probability that the result satisfies the task |

For `routing` and `tool_selection`, supply 1 to 64 names. For paired inputs, use a JSON object as `state`, for example `{"query":"Where is the order?","content":"Shipped today."}`.

## Ask your own questions

Use `questions` instead of `task`. Choose `model` explicitly to use the larger model.

```json
{
  "model": "d1-3B",
  "state": "Two charges on the same day. Please refund one.",
  "questions": {
    "refund": {"type": "noul", "instructions": "Does the customer want a refund?"},
    "team": {"type": "choice", "instructions": "Which team should respond?", "criteria": {"billing": "Payment issues", "support": "Product faults"}},
    "urgency": {"type": "score", "instructions": "How urgent is this?", "criteria": ["Can wait", "Today", "Now"]}
  }
}
```

- `answers.refund.noul` is the probability of yes. To define both outcomes, pass `criteria` with `true` and `false` descriptions.
- `answers.team.choice` is a label. Supply 1 to 64 labels as a list or map each label to a description.
- `answers.urgency.score` is the expected level, starting at zero. Supply 2 to 10 levels in ascending order.

Test your labels on real examples before relying on the scores. They are estimates, not permission to act.

## Add images or sound

Put media next to `state`, not inside it. Send up to four images or one WAV recording, never both in one call. Replace the placeholders with base64 data without line breaks. URLs and paths are not accepted.

```json
{
  "state": "Check the photo.",
  "images": ["data:image/png;base64,<PNG bytes>"],
  "questions": {
    "match": {"type": "noul", "instructions": "Does the photo show a cat?"}
  }
}
```

Use `data:image/jpeg;base64,` for JPEG. For sound, replace `images` with `"files": ["data:audio/wav;base64,<WAV bytes>"]`. Only Omni accepts sound. With media you can set `state` to `null`. The request limit is 8 MiB after base64 encoding. Use a string, array or object for `state` (up to 65,536 UTF-16 units), at most 16 questions and up to 4,096 UTF-16 units per instruction. Shorten the input if it exceeds the model context.

## Switch from older models

Remove the Decisions training extension from `vis.yml`. Download a D1 model and use its name instead of a checkpoint or alias. The gateway no longer trains or imports models. Old checkpoints are not converted or deleted.
