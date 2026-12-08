# Decision models

Decision models answer typed `choice`, `score`, and `noul` questions on the gateway. One call can
classify a refund request, rate its urgency, and say whether it qualifies. Local models use
downloaded ONNX bundles.

Laya and GLiNER also score whether to act or escalate. Test both heads on representative labels
before setting your review and action policy. For tasks that need files or tools, use an
[agent](python-sdk.md).

## Download the baseline

Install Vis on the gateway and download the inference bundle there. Remote clients need a
[secured gateway](gateway-service.md#connect-from-another-machine).

```bash
vis-agent decisions models status
vis-agent decisions models download --model laya-typed-decisions
```

`status` lists pinned revisions and which bundles are installed. Downloads check the archive and
file inventory. For training, download the full checkpoint too.

```bash
vis-agent decisions models download --model laya-typed-decisions --training
```

The `assets-pack` release holds the pinned FP32 bundles, full checkpoints, and voice assets.
Downloads print inference and checkpoint paths. Install Python dependencies separately while online.
Allow many gigabytes for bundles, checkpoints, dependencies, and exports.
[Licenses and provenance](https://github.com/Blockether/vis/blob/main/THIRD_PARTY_MODELS.md)

The [vis-decisions extension](https://github.com/Blockether/vis-decisions) supplies the Python
client and a pinned Transformers 5 training environment for Laya, GLiNER2.5, Decision 2.0, and D3.

### Choose INT8 for inference

If `vis-agent decisions models status` lists `int8` for the model, run
`vis-agent decisions models download --model NAME --precision int8`. FP32 and INT8 live in separate
directories.

| Scope | Setting | Result |
| --- | --- | --- |
| Request | `precision="int8"` in `Decisions.infer` | Fails if INT8 is unavailable |
| Request | `precision="fp32"` in `Decisions.infer` | Overrides gateway default |
| Gateway | `VIS_DECISION_PRECISION=int8` | Pinned models without INT8 fall back to FP32. Unset defaults to FP32. |

Training, uploads, and imports use FP32. Test INT8 on your data before switching. Only the first
request sped up in these tests. Disagreements came from close FP32 scores for the top two options.

| Model | INT8 size | FP32 size | Test set | FP32 accuracy | INT8 accuracy | Match with FP32 |
| --- | ---: | ---: | --- | ---: | ---: | ---: |
| `laya-typed-decisions` | 366 MB | 1057 MB | typed-decisions test, 2000 labels | 76.60% | 76.65% | 98.3% |
| `gliner2.5-small` | 70 MB | 293 MB | SST-2 and AG News, 2072 labels | 80.94% | 80.55% | 98.5% |
| `decision2.0-kai-0.6b` | 512 MB | 1437 MB | SST-2 and AG News, 2072 labels | 84.99% | 84.51% | 98.9% |

## Ask from Python

Install vis-decisions for `Decisions` in your app or the project interpreter `py` uses. For training
in `py3`, load the extension. Set
[`VIS_GATEWAY_URL` and `VIS_GATEWAY_TOKEN`](python-sdk.md#connect-to-a-gateway-and-run-a-task).
Keep the token out of code and logs.

```python
import os

from blockether.vis_decisions import Decisions
from blockether.vis import Client

with Client.gateway(os.environ["VIS_GATEWAY_URL"], token=os.environ["VIS_GATEWAY_TOKEN"]) as gateway:
    decisions = Decisions(gateway)
    print(decisions.list_models())  # Installed and in-memory states; nothing is downloaded.
    answer = decisions.infer(
        model="laya-typed-decisions",
        state="A damaged item needs a refund",
        questions={
            "intent": {"type": "choice", "instructions": "Choose a request", "criteria": ["refund", "repair"]},
            "urgency": {"type": "score", "instructions": "Rate urgency", "criteria": ["low", "medium", "high"]},
            "refundable": {"type": "noul", "instructions": "Can the item be refunded?"},
        },
    )
    print(answer["answers"], answer["routing"]["model"])
```

These calls use installed models and dependencies. For a missing model, `Decisions.infer` raises
`blockether.vis.errors.GatewayError` with `status == 409`. Download it with the CLI. Use
`act_probability` to test your review rule.

### Handle long inputs

Each question's budget includes its state, type, instructions, options, and structural tokens.
Objects and lists count as JSON. GLiNER adds criterion text and action labels. Decision 2.0 and D3
add option keys, descriptions, and prompt text.

| Model family | Tokens per question | Above the limit |
| --- | --- | --- |
| GLiNER | Bundle's `max_position_embeddings` in `encoder_config/config.json`, capped at 2,048 | Rejected |
| Decision 2.0 Eos | 16,384 | Rejected |
| Decision 2.0 Kai | 8,192 | Rejected |
| D3 | 16,384 | Rejected |
| Laya | Bundle's `max_len` in `config.json`, default 512 | Truncated |

For models that reject long inputs, Vis checks with the installed tokenizer before inference. The
exact limit passes. Character counts are unreliable. The client needs no tokenizer.

| Behavior | What to do |
| --- | --- |
| `GatewayError`, `status == 400`, `code == "input-too-long"` | Read `input_tokens` and `max_input_tokens` (both `None` if no valid counts). Shorten the state, instructions, or criteria named in the error. Retest with less context. |
| Laya truncation | Laya trims instructions and options to fit the head, then keeps state tokens from the start up to the remaining limit. Put key context first. |

### Ask OpenAI decision models

Use `openai/<id>`, such as GPT-6 Luna, for the same typed questions and answer format without a
local bundle. Each request sends state to OpenAI and incurs API charges. Use text inputs.

Set `OPENAI_API_KEY` on the gateway or configure [`openai` with an API key](configuration.md).
ChatGPT (Codex) sign-in can't authenticate to this API.

```python
answer = decisions.infer(
    model="openai/gpt-6-luna",
    state="A damaged item needs a refund",
    questions={"intent": {"type": "choice", "instructions": "Choose a request", "criteria": ["refund", "repair"]}},
)
print(answer["answers"]["intent"]["choice"], answer["routing"]["provider"])  # refund openai
```

| Result | Meaning |
| --- | --- |
| `decisions.list_models()` | OpenAI models have `"residency": "remote"` and `available` is `true` when the gateway has a key. |
| `GatewayError` with `status == 409` | Supply a usable API key. |
| Answer | No `action` score. A declined question returns `{"type": "refusal"}`. |

## Train locally with the Python SDK

Training and export use local CPU, RAM, and disk. Install the
[training runtime](https://github.com/Blockether/vis-decisions#development) with Python 3.12.
Inference-only clients can skip it. Get a verified checkpoint with the CLI or
`TrainingBundle.fetch("laya-typed-decisions@<revision>", "cache")`. `TrainingBundle.open` and
`train` use local weights.

To train in Vis, [declare the extension](extension-packages.md#declare-packages-in-configuration).

```yaml
extensions:
  vis-decisions:
    source: https://github.com/Blockether/vis-decisions
    version: "0.6.0"
```

In a project session, ask:

> Train this checkpoint with train.jsonl, eval.jsonl, config.json and policy.json. Save a new version without activating it.

Vis verifies the checkpoint, trains, and reports validation results. Use separate labeled rows in
`train.jsonl` and `eval.jsonl`. Each Laya row has a `state`, one `question` (`choice`, `score`,
or `noul`), its integer option index in `target`, and `action` (`0` act, `1` escalate).

```json
{"state":"A damaged item needs a refund","question":{"type":"choice","instructions":"Choose a request","criteria":["refund","repair"]},"target":0,"action":1}
```

Set training options in `config.json` and choose minimum held-out accuracy per head in `policy.json`
for your use case.

```json
{"epochs":1,"learning_rate":0.00001,"train_encoder":false,"max_steps":100}
```

```json
{"min_decision_accuracy":0.8,"min_action_accuracy":0.8}
```

| Optional `config.json` key | Effect |
| --- | --- |
| `"device"` | `auto`, `cpu`, `mps`, or `cuda`. MPS refuses to start with `PYTORCH_ENABLE_MPS_FALLBACK` set to prevent silent CPU fallback. Use `"device": "cpu"` if MPS fails. |
| `"lora": {"rank": 16}` | Train small adapters. Keep `train_encoder` false. Checkpoints store full merged weights. |

`Trainer.train` trains, exports, and opens the FP32 graph to validate it.

```python
from blockether.vis_decisions import Trainer, TrainingBundle

base = TrainingBundle.open("/path/printed/by/download/training")
with Trainer(base) as trainer:
    result = trainer.train(
        train_data="train.jsonl",
        eval_data="eval.jsonl",
        training_config="config.json",
        validation_policy="policy.json",
        output_dir="my-new-version",  # must not exist yet
        progress=lambda event: print(event["stage"]),
    )
print(result.checkpoint_dir, result.inference_bundle, result.validation_report)
```

| Output or next step | Use |
| --- | --- |
| `result.checkpoint_dir` | Full checkpoint. Open it with `TrainingBundle.open` in a new process to [train again](#resume-or-continue-training) or export offline. |
| `inference_bundle` | ONNX FP32 graph, tokenizer, config, and provenance. Training rows and checkpoint weights stay private. |
| Export without training | Open the full checkpoint and call `trainer.prepare(eval_data=..., validation_policy=..., output_dir=...)` with a new output directory. |
| Export or validation fails | No deployable bundle. The checkpoint may remain for diagnosis. |

### Choose and train a GLiNER2.5 model

Fastino's GLiNER2.5 can replace Laya for classification and act or escalate scores. In Vis, these
models only classify and score decisions. Try the small model for limited memory or CPU,
multilingual for other languages, or Decide 1B if smaller English models fall short. Test on
held-out labels.

| Model ID | Text language | Fastino model | FP32 bundle size | Checkpoint size |
| --- | --- | --- | --- | --- |
| `gliner2.5-small` | English | Small multi-task, lowest CPU and memory | 293 MB | 263 MB |
| `gliner2.5-base` | English | Default multi-task | 749 MB | 694 MB |
| `gliner2.5-decide` | English | Classification | 1.75 GB | 1.80 GB |
| `gliner2.5-decide-1b` | English | Large classification | 4.14 GB | 4.41 GB |
| `gliner2.5-multi` | Many languages | Multilingual multi-task | 1.13 GB | 960 MB |
| `gliner2.5-multi-decide` | Many languages | Multilingual classification | 1.13 GB | 998 MB |

| Resource for `gliner2.5-decide-1b` | Requirement or measurement |
| --- | --- |
| Gateway memory | Reserves about 6 GB. Default `VIS_DECISION_MEMORY_BUDGET_MB` of 8,192 MB fits this model alone. |
| Training RAM | Peak 23 GB at batch size 2. Larger batches need more. |
| FP32 export RAM | Peak 10 GB |
| Free disk | At least 25 GB for checkpoint, trained version, and upload archive |
| Input | Up to 2,048 tokens per question |
| Downloads | Each archive has three ordered parts below the asset limit. The downloader verifies the parts, joins them without changing precision, and verifies the archive. |

Download the gateway bundle, plus the checkpoint if training.

```bash
vis-agent decisions models download --model gliner2.5-base
# Or choose another model ID from the table, for example:
vis-agent decisions models download --model gliner2.5-multi
```

```bash
vis-agent decisions models download --model gliner2.5-base --training
# Or train another model from the table, for example:
vis-agent decisions models download --model gliner2.5-multi --training
```

`TrainingBundle.open` picks the family from verified provenance.
`TrainingBundle.fetch("<model>@<revision>", "cache")` downloads a pinned checkpoint.

Use Laya's JSONL format and both accuracy thresholds. Example `config.json` settings are
`{"epochs":1,"max_steps":100,"encoder_lr":0.00001,"task_lr":0.0005}`.

```python
from blockether.vis_decisions import Trainer, TrainingBundle

base = TrainingBundle.open("/path/to/gliner-training")
with Trainer(base) as trainer:
    result = trainer.train(
        train_data="train.jsonl",
        eval_data="eval.jsonl",
        training_config="gliner-config.json",
        validation_policy="policy.json",
        output_dir="my-gliner-version",  # must not exist yet
        progress=print,
    )
print(result.checkpoint_dir, result.inference_bundle, result.validation_report)
```

| `progress` event | When and what it reports |
| --- | --- |
| `training` at start | Start `step` and `max_steps`, without `epoch` or `loss` |
| Later `training` | First step, roughly each percent, and last step. Fields are `step`, `max_steps`, `epoch`, and `loss`. An `epoch` of `0.5` is half a pass. |
| After training | `checkpoint_saved`, `exporting`, then `validated` |

### Choose and train Decision 2.0

If GLiNER2.5 falls short and you can set your own review rule without an action score, test Decision
2.0 and [D3](#choose-and-train-d3) on your labels. Decision 2.0 is from vLLM Semantic Router.

| Model | Model ID | FP32 bundle download | Checkpoint download |
| --- | --- | --- | --- |
| Decision 2.0 Eos 0.8B | `decision2.0-eos-0.8b` | 1.76 GB | 1.52 GB |
| Decision 2.0 Kai 0.6B | `decision2.0-kai-0.6b` | 1.44 GB | 1.23 GB |

| Question or output | Rule |
| --- | --- |
| `choice` | 2 to 64 options |
| `score` | 2 to 10 levels. Kai's published weights use the publisher's fixed probability offsets at five levels. Versions trained or exported from a checkpoint skip them. |
| `noul` | For training, use `target` of `0` for false or `1` for true. |
| `action` | No action head. Answers omit `action`. Training ignores it. Reports and job metrics show `action_accuracy: null`. |

Measurements on Apple M4 Max with 4 CPU threads:

| Resource | Eos | Kai |
| --- | --- | --- |
| Reserved gateway memory | 4,312 MB | 4,096 MB |
| About 2,000 tokens | About 2 seconds | About 2 seconds |
| 8,192 tokens | About 8 seconds | About 17 seconds |
| 16,384 tokens | About 19 seconds | Above the token limit |
| Peak memory per question at token limit | About 4.2 GB | About 3.3 GB |
| Peak training RAM with default batch size 1, FP32 export included | About 16 GB | About 12 GB |

Default `VIS_DECISION_MEMORY_BUDGET_MB` of 8,192 MB fits one model. Set at least 8,408 MB for both.
Load takes about 1.3 seconds on the first question. Larger batches need more RAM. Keep at least 15
GB free for checkpoint, trained version, and upload archive.

For Eos, replace Kai's ID with `decision2.0-eos-0.8b`. Get the checkpoint only if training.

```bash
vis-agent decisions models download --model decision2.0-kai-0.6b
vis-agent decisions models download --model decision2.0-kai-0.6b --training
```

Use GLiNER2.5's JSONL format and training settings. You can omit `action`. Set
`min_decision_accuracy` in `policy.json`. The trainer rejects `min_action_accuracy`. Use
`Trainer.train` as for GLiNER2.5, or set `model_id` for
[gateway training](#train-on-the-gateway-instead).

### Choose and train D3

D3 (Decision 3.0) from vLLM Semantic Router returns a probability per option. Compare Edge, Lite,
and Decision 2.0 on your labels.

| Model | Model ID | FP32 bundle download | Checkpoint download |
| --- | --- | --- | --- |
| D3 Edge | `d3-edge` | 1.03 GB | 0.80 GB |
| D3 Lite | `d3-lite` | 1.56 GB | 1.20 GB |

D3 uses Decision 2.0's answer fields without `action`. Use 1 to 64 options for `choice`, 2 to 10
distinct `score` levels, and optional `criteria` for `false` and `true` in `noul`.

Vis bundles text only. The original model also reads images and video. Vis uses FP32, and the
original uses BF16. Probabilities can differ in the third decimal place.

Measurements on Apple M4 Max with 4 CPU threads:

| Resource | Edge | Lite |
| --- | --- | --- |
| Reserved gateway memory | 4,096 MB | 4,308 MB |
| About 2,000 tokens | About 0.9 seconds | About 1.8 seconds |
| 16,384 tokens | About 13 seconds | About 19 seconds |
| Load before first question | About 6 seconds | About 10 seconds |
| Peak memory at 16,384 tokens | About 3.2 GB | About 4.2 GB |
| Peak RAM training all weights, FP32 export included | About 7.6 GB | About 11.4 GB |
| Free disk for checkpoint, trained version, and upload archive | At least 10 GB | At least 14 GB |

Default `VIS_DECISION_MEMORY_BUDGET_MB` of 8,192 MB fits one model. Set at least 8,404 MB for both.
Question memory grows linearly with length and counts against the reserve. Training used short rows
and default batch size 1. Longer rows and larger batches need more RAM. LoRA and `max_input_tokens`
reduce it.

Use `d3-lite` in place of Edge for Lite. Pass the same ID as `model` for
[inference](#ask-from-python). Download the full checkpoint if training.

```bash
vis-agent decisions models download --model d3-edge
vis-agent decisions models download --model d3-edge --training
```

| Training detail | Value |
| --- | --- |
| Checkpoint | Text weights and 255-way answer-code readout only. The image and video encoder stays out. |
| Target | Training raises the answer-code score of the `target` option. |
| LoRA | `lora` in `config.json` trains adapters only. Each checkpoint merges full weights. Export uses FP32. |
| SDK | vis-decisions 0.6.0 or newer |
| Inputs and metrics | Follow Decision 2.0 for JSONL, `policy.json`, `action_accuracy: null`, and gateway `model_id`. |
| Config example | `{"max_steps":100,"encoder_lr":0.00001,"task_lr":0.0005,"lora":{"rank":16}}`. Cap `max_input_tokens` at 16,384. |

### Resume or continue training

Set `checkpoint_steps` to save during training. Laya and GLiNER examples:

```json
{"epochs":3,"learning_rate":0.00001,"max_steps":5000,"checkpoint_steps":500}
```

```json
{"epochs":3,"batch_size":8,"encoder_lr":0.00001,"task_lr":0.0005,"checkpoint_steps":500}
```

Here `train` replaces `output_dir/checkpoint` every 500 steps, emits `checkpoint_saved`, and
records saved `steps`, planned `max_steps`, and `status` in `output_dir/training_report.json`. A
run can plan up to 100,000 steps.

After a failure or stop, reopen the last checkpoint. To resume, reuse its rows and settings. The
same calls work for every family.

```python
stopped = TrainingBundle.open("my-new-version/checkpoint")
with Trainer(stopped) as trainer:
    result = trainer.train(
        train_data="train.jsonl",
        eval_data="eval.jsonl",
        training_config="config.json",
        validation_policy="policy.json",
        output_dir="my-new-version-2",  # must not exist yet
        progress=print,
    )
```

| Run | Result |
| --- | --- |
| Same rows and settings | First event reports the saved step. Training uses remaining rows in order. The optimizer and GLiNER warmup restart, so results can differ. You can change `checkpoint_steps`. |
| New rows or settings | Starts at step 0 from saved weights. Both kinds of run record the starting checkpoint as `parent_revision` in `PROVENANCE.json`. |
| Partial checkpoint | Stores a digest of rows and settings without the rows. |
| Failed export or validation | `output_dir` keeps the final checkpoint without inference files. |

## Publish explicitly and select a version

Connect as in [Ask from Python](#ask-from-python). Publish the inference bundle with
`Decisions.upload_model(result)`. The gateway verifies the stream, tests both heads if present, and
registers an immutable `sha256-...` version. Aliases keep their targets.

Allow disk space for the ZIP and extracted copy. The SDK and gateway limit each to 6,000,000,000
bytes. The gateway accepts one upload at a time.

```python
import os

from blockether.vis_decisions import Decisions
from blockether.vis import Client

with Client.gateway(os.environ["VIS_GATEWAY_URL"], token=os.environ["VIS_GATEWAY_TOKEN"]) as gateway:
    decisions = Decisions(gateway)
    print(decisions.list_models())
    published = decisions.upload_model(result, progress=lambda sent, total: print(sent, total))
    ref = published["model_ref"]
    print(decisions.get_model(ref))
    decisions.activate_model("my-case", ref)  # creates a previously unused alias
    answer = decisions.infer(
        model="my-case",
        state="A damaged item needs a refund",
        questions={
            "intent": {"type": "choice", "instructions": "Choose a request", "criteria": ["refund", "repair"]},
            "urgency": {"type": "score", "instructions": "Rate urgency", "criteria": ["low", "medium", "high"]},
            "refundable": {"type": "noul", "instructions": "Can the item be refunded?"},
        },
    )
    print(answer["answers"], answer["routing"])
```

To replace an alias, read `decisions.get_alias("my-case")["model_ref"]` and pass it as
`expected_current=...` to `activate_model`. A concurrent update produces a conflict and stays in
place. The immutable ref and `laya-typed-decisions` baseline work independently of aliases.

After an upload timeout, call `get_model("sha256-" + archive_digest)` to check registration before
retrying.

## Train on the gateway instead

| Prepare the gateway | Value |
| --- | --- |
| `VIS_DECISION_TRAINING_PYTHON` | Python 3.12 executable in a prepared vis-decisions environment for all families. Install dependencies yourself. |
| `VIS_DECISION_TRAINING_DATA_ROOT` | Directory of approved JSONL and JSON files. Pass filenames only. The API rejects client paths and raw uploads. |
| Checkpoint | Download the pinned version with `--training`. |
| Limits | 16 MiB per dataset, 16 KiB per config or policy file, one job at a time, two hours by default. Inference is blocked while training holds the model budget. |

```python
job = decisions.start_training(
    train_data="train.jsonl", eval_data="eval.jsonl",
    training_config="config.json", validation_policy="policy.json",
)
print(decisions.get_training_job(job["job_id"]))
# Call get_training_job again to observe stages, steps, metrics and model_ref.
# decisions.cancel_training_job(job["job_id"]) cancels a running job;
# after completion, it deletes the private resumable checkpoint.
```

Laya is the default. For [GLiNER2.5](#choose-and-train-a-gliner2-5-model),
[Decision 2.0](#choose-and-train-decision-2-0), or [D3](#choose-and-train-d3), supply approved
data, GLiNER settings, and a `model_id` such as `"gliner2.5-multi"`, `"decision2.0-kai-0.6b"`, or
`"d3-edge"` to `decisions.start_training(...)`. Status shows `model_id`, stage, progress, metrics,
and final `model_ref`.

The gateway stages input and starts an isolated offline CPU worker. It saves a private checkpoint
and validates a new FP32 version. It uses one thread per physical core (performance core on Apple
silicon). Set `VIS_DECISION_TRAINING_THREADS` to 1–1024 to override.

| Continue a job | Rule |
| --- | --- |
| Completed or failed | Keep the job and pass its `job_id` as `source_job_id`. Use the same `model_id`. Cross-family resumes fail. |
| Failed or timed out with `checkpoint_steps` | Resumes the saved step with the same data and settings. Different inputs start from saved weights at step 0. |
| Cancelled | Cannot resume. |

Training leaves existing aliases and versions in place, even on failure, interruption, or
cancellation. Validate on representative held-out data before calling `activate_model` separately or
using weights for autonomous actions. A small sample cannot establish safety for your domain.

- [Configure an extension](configuration.md)
- [Open a session for training](sessions.md)
