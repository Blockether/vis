# Decision models

Use D3 Edge for text, JSON or images. Liquid D1 also supports images, and D1 Omni accepts WAV audio. Send a task or a set of questions to `POST /v1/systemone`. Vis returns scores, not generated text. A request never runs a tool, routes a message or interrupts work.

## Install on the gateway

Install the shared libraries from [llama.cpp 1.1.1](https://github.com/ggml-org/llama.cpp/tree/1579b0254) together with their GGML backends. Set `VIS_D3_LIB_DIR` to the absolute path of the directory containing `libllama` before starting Vis. Without it, Vis looks in `inference/` next to the executable, then in the Homebrew `llama.cpp` library directory on macOS. Vis runs D3 Edge in process. You do not need a model server.

Install [`d3-edge`](https://huggingface.co/ggml-org/vllm-d3-edge-GGUF), the default decision model. The [Apache-2.0](https://www.apache.org/licenses/LICENSE-2.0) download is one Q8_0 GGUF file (int8, 806,232,480 bytes). By default, Vis skips the image projector:

```sh
vis decisions models download --model d3-edge
vis decisions models status
```

For images, install `libmtmd` from the same llama.cpp build and add the Q8 projector (115,923,744 bytes). This leaves text requests on the same model:

```sh
vis decisions models download --model d3-edge --projector
vis infer --model d3-edge --image receipt.png --task routing --criteria '["expense","other"]'
```

Check `projector_installed` on the `d3-edge` row of `GET /v1/decisions/models`. Vis accepts still images, not video files.

Vis verifies the file against the pinned digest and stores it under `<vis-home>/models/decisions`. Set `VIS_DECISION_MODELS_DIR` for both the download and the gateway to use another directory. `GET /v1/decisions/models` reports installation and load state.

In Companion, open **Settings** → **Engines** → **Decision models**. Choose **Download and load** for `d3-edge`. **Test** sends a sample intent request to System One. To do the same preparation from a client, send `POST /v1/decisions/models/d3-edge/load` without a body.

## Liquid AI models

Choose `d1-omni-600M` (670 MB) or `d1-3B` (3.46 GB). Both need `libllama` and `libmtmd` from the same llama.cpp build. Set `VIS_D1_LIB_DIR` if they are in a custom directory.

Read the [LFM Open License](https://huggingface.co/LiquidAI/d1-omni-600M-GGUF/blob/main/LICENSE). Its commercial terms include a USD 10 million annual revenue threshold. In **Decision models**, expand the model and confirm the licence before downloading. From the CLI, add `--accept-license` to `vis decisions models download --model d1-3B` only if you agree. From the API, send `{"accept_license":true}` to `POST /v1/decisions/models/d1-3B/load`. Replace the model ID for Omni. Loading an installed model does not require another download.

**D3 Edge idle timeout** defaults to one hour. Set it separately from speech models. After the timeout, the gateway releases memory but keeps the verified weights on disk. The next request loads them again.

## Run a decision from the terminal

```sh
vis infer --state 'Where is my order?' --task intent
vis infer --model d1-3B --image page.png --image detail.jpg --task completion --state 'Is the form complete?'
vis infer --audio question.wav --task intent
```

`vis infer` uses D3 Edge for text and D1 Omni for media unless you pass `--model`. Install the selected model first. Use `--state-json` for JSON and `--questions` for custom questions instead of a preset.

## Call a task

Send this JSON to `POST /v1/systemone` on the gateway:

```json
{
  "state": "My payment went through twice.",
  "task": "routing",
  "criteria": ["billing", "technical support"]
}
```

Read `answers.routing.choice`. The key under `answers` is the task name. `state` is required. Send a string, array or object. For all three models, `images` accepts up to four JPEG or PNG data URLs. Omni also accepts one WAV data URL in `files` instead of images. Use base64. With media you can set `state` to `null`.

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

Use `questions` instead of `task`. You can omit `model`; it defaults to `d3-edge`.

```json
{
  "model": "d3-edge",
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

## Call from a Rust extension

Use `cx.decision_models().await?` to check which models are installed. Choose a model for each call. The SDK defaults to D3 Edge for text or JSON and D1 Omni for media. It never downloads weights.

```rust
use vis_extension::services::{DecisionModel, DecisionTask, Infer};

let text = cx.infer(Infer::new("Can I return this?", DecisionTask::Intent)).await?;
let photo = cx.infer(
    Infer::new("Find the receipt", DecisionTask::Completion)
        .model(DecisionModel::D1ThreeB)
        .jpeg(&jpeg_bytes),
).await?;
let voice = cx.infer(
    Infer::new(serde_json::Value::Null, DecisionTask::Intent).wav(&wav_bytes),
).await?;
```

Chain `.png()` and `.jpeg()` to send several images. Use `DecisionTask::Questions` for a JSON object of custom questions. The reply has one `DecisionResult` in `answers` for each question. For speech to text or text to speech, use `cx.speech()` instead.

## Request limits

The request body limit is 8 MiB. Send up to 65,536 UTF-16 units for `state`, at most 16 questions and up to 4,096 UTF-16 units per instruction. Shorten the input if it exceeds the model context.

## Switch from older models

Remove the Decisions training extension from `vis.yml`. Download `d3-edge` and use that ID in place of any previously explicit model, checkpoint or alias. For D3 Edge without a projector, send non-null `state` and omit `images` and `files`. The gateway no longer trains or imports models. Old checkpoints are not converted or deleted.
