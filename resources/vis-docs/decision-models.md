# Decision models

Decision models answer typed `choice`, `score`, and `noul` questions on your gateway. For example,
one call can classify a refund request, rate its urgency, and say whether the item is refundable.
The gateway loads a downloaded ONNX bundle.

Laya and GLiNER also score whether to act or escalate. Test both heads on representative labels
before you set a review rule. The published baseline is not a policy for autonomous actions.

## When to use

- **Your application classifies requests into a fixed set of labels, such as refund or repair.**
  Ask a typed `choice` question [from Python](#ask-from-python).
- **You also need a rating or a direct answer, such as the urgency of a request.** Ask `score` and
  `noul` questions in the [same call](#ask-from-python).
- **You must decide when a person reviews a result.** Evaluate the action score of
  [Laya and GLiNER2.5 answers](#ask-from-python) on your own labels.
- **Your requests are not in English, your gateway has little memory or CPU, or the smaller models
  classify your English requests badly.** Choose a multilingual, the small, or the large Decide 1B
  [GLiNER2.5 model](#choose-and-train-a-gliner2-5-model).
- **The GLiNER2.5 models do not answer your questions well enough, and you need no action score.**
  Evaluate the [Decision 2.0 models](#choose-and-train-decision-2-0) and the
  [D3 models](#choose-and-train-d3) on your own labels.
- **The baseline does not fit your data.**
  [Train with your own labels](#train-locally-with-the-python-sdk). Then
  [publish a verified version and select it](#publish-explicitly-and-select-a-version).
- **Long training stops before it completes, or you have new labels for a trained version.**
  [Resume or continue training](#resume-or-continue-training).
- **A long input fails or loses late context.** Check the
  [token budget and truncation policy](#handle-long-inputs).
- **You have no local bundle, or you want a second opinion from OpenAI.** Ask an
  [OpenAI decision model](#ask-openai-decision-models) with the same questions.

For open work that needs files or tools, run an agent task with the [Python SDK](python-sdk.md).

## Download the baseline

The `assets-pack` release holds pinned FP32 inference bundles and full training checkpoints next to
the voice assets. The gateway does not download weights at startup. The
[vis-decisions extension](https://github.com/Blockether/vis-decisions) supplies the Python client
and one pinned training environment with Transformers 5 for Laya, GLiNER2.5, Decision 2.0, and D3.

Install Vis on the gateway machine. Then check the model status and download the bundle:

```bash
vis-agent decisions models status
vis-agent decisions models download --model laya-typed-decisions
```

The status command lists each pinned revision and shows whether its inference bundle is installed.
The download verifies the archive and file inventory. If you plan to train, download the full
checkpoint too:

```bash
vis-agent decisions models download --model laya-typed-decisions --training
```

The command prints the inference and training directories. It does not download or install Python dependencies.
Install the training runtime while you have network access. Leave many gigabytes free for checkpoints,
FP32 bundles, dependencies, and exports. Check licenses and provenance in
[`THIRD_PARTY_MODELS.md`](https://github.com/Blockether/vis/blob/main/THIRD_PARTY_MODELS.md).

Only the gateway needs the inference bundle. Remote clients need a
[secured gateway](gateway-service.md#connect-from-another-machine).

### Choose INT8 for inference

If `vis-agent decisions models status` lists an `int8` entry for your model, install it with
`vis-agent decisions models download --model NAME --precision int8`. INT8 and FP32 bundles use
separate directories.

| Scope | Setting | Result |
| --- | --- | --- |
| One request | `precision="int8"` in `Decisions.infer` | Fails if INT8 is unavailable |
| One request | `precision="fp32"` in `Decisions.infer` | Overrides the gateway default |
| Gateway | Set `VIS_DECISION_PRECISION` to `int8` | Pinned models without INT8 use FP32. Without the setting, the default is FP32. |

Training, uploads, and imported versions still use FP32. Test INT8 on your data before you switch.
In these tests, INT8 sped up the first request but not later ones. The answers differed only when
FP32 gave the top two options close scores. Agreement is the share of answers that match FP32.

| Model | INT8 size | FP32 size | Test set | FP32 accuracy | INT8 accuracy | Agreement |
| --- | ---: | ---: | --- | ---: | ---: | ---: |
| `laya-typed-decisions` | 366 MB | 1057 MB | typed-decisions test, 2000 labels | 76.60% | 76.65% | 98.3% |
| `gliner2.5-small` | 70 MB | 293 MB | SST-2 and AG News, 2072 labels | 80.94% | 80.55% | 98.5% |
| `decision2.0-kai-0.6b` | 512 MB | 1437 MB | SST-2 and AG News, 2072 labels | 84.99% | 84.51% | 98.9% |

## Ask from Python

Install vis-decisions in your application environment or the project interpreter that `py` uses.
The package supplies `Decisions` for gateway inference.
For local training tools in `py3`, use the vis-decisions extension.

Set `VIS_GATEWAY_URL` and `VIS_GATEWAY_TOKEN` as in
[Connect to a gateway and run a task](python-sdk.md#connect-to-a-gateway-and-run-a-task). Keep the
token out of code and logs.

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

Neither call downloads models or installs dependencies. If the model is missing, `Decisions.infer`
raises `blockether.vis.errors.GatewayError` with `status == 409`. Download the model with the CLI.
The baseline `act_probability` helps you evaluate the model. It does not authorize an action.

### Handle long inputs

The state, question type, instructions, option text, and structural tokens share each question's
budget. The gateway counts object and list states as JSON text. GLiNER also counts criterion text
and action labels. Decision 2.0 and D3 also count option keys, descriptions, and prompt text.

| Model family | Token limit for each question | Above the limit |
| --- | --- | --- |
| GLiNER | `max_position_embeddings` in `encoder_config/config.json` of the installed bundle, and at most 2,048 | The gateway rejects the question |
| Decision 2.0 Eos | 16,384 | The gateway rejects the question |
| Decision 2.0 Kai | 8,192 | The gateway rejects the question |
| D3 | 16,384 | The gateway rejects the question |
| Laya | `max_len` in the installed `config.json`, 512 by default | Laya truncates the input |

For models that reject long inputs, the gateway checks the limit before inference.
Inputs exactly at the limit are valid. It counts tokens with the installed tokenizer,
so you do not need a tokenizer in your application. Character counts cannot predict the limit.

On rejection, `Decisions.infer` raises `GatewayError` with `status == 400` and
`code == "input-too-long"`. The `input_tokens` and `max_input_tokens` attributes give the count
and limit. Both are `None` if the gateway supplies no valid counts. The error identifies the state, instructions, or criteria to shorten. Check your results with less context.

Laya trims the instructions and options to fit the question head. It then fills the remaining
space with state tokens from the start. Put important context first.

### Ask OpenAI decision models

An OpenAI classifier such as GPT-6 Luna answers the same typed questions in the same format.
Each request makes a paid OpenAI API call and sends the state to OpenAI. You cannot send images.

Set `OPENAI_API_KEY` on the gateway or add the `openai` provider with a key as in
[Configuration](configuration.md). A ChatGPT (Codex) sign-in does not work with the OpenAI
Decisions API. Use `openai/<id>` as the model name:

```python
answer = decisions.infer(
    model="openai/gpt-6-luna",
    state="A damaged item needs a refund",
    questions={"intent": {"type": "choice", "instructions": "Choose a request", "criteria": ["refund", "repair"]}},
)
print(answer["answers"]["intent"]["choice"], answer["routing"]["provider"])  # refund openai
```

`decisions.list_models()` reports OpenAI models with `"residency": "remote"` and sets `available`
to `true` when the gateway has a key. Without a usable key, `Decisions.infer` raises `GatewayError`
with `status == 409`. Answers omit the `action` score. If OpenAI declines a question, its answer
is `{"type": "refusal"}`.

## Train locally with the Python SDK

Training and export need local CPU, RAM, and disk. A client that only asks questions does not
load the training runtime. To train in Python, install the
[vis-decisions runtime](https://github.com/Blockether/vis-decisions#development) with Python 3.12.
Open the verified checkpoint from the CLI with `TrainingBundle.open`. Neither `open` nor `train`
downloads weights. To download a pinned checkpoint, call
`TrainingBundle.fetch("laya-typed-decisions@<revision>", "cache")`.

To train in Vis, add this [extension declaration](extension-packages.md#declare-packages-in-configuration):

```yaml
extensions:
  vis-decisions:
    source: https://github.com/Blockether/vis-decisions
    version: "0.6.0"
```

Open a session in the project and ask:

> Train this checkpoint with train.jsonl, eval.jsonl, config.json and policy.json. Save a new version without activating it.

Vis verifies the checkpoint, runs training, and reports the validation results.

Put training examples in `train.jsonl` and different labeled examples in `eval.jsonl`. For Laya, each line needs `state`,
one `question`, an integer `target` option index, and `action`. Set `action` to `0` for act or `1`
for escalate. You can label `choice`, `score`, and `noul` questions. Here is a training row:

```json
{"state":"A damaged item needs a refund","question":{"type":"choice","instructions":"Choose a request","criteria":["refund","repair"]},"target":0,"action":1}
```

Put training settings in `config.json` and the minimum held-out accuracy for each head in
`policy.json`. Choose thresholds for your use case, not from these examples:

```json
{"epochs":1,"learning_rate":0.00001,"train_encoder":false,"max_steps":100}
```

```json
{"min_decision_accuracy":0.8,"min_action_accuracy":0.8}
```

These optional settings go in `config.json`:

| Setting | Effect |
| --- | --- |
| `"device"` | Select `auto`, `cpu`, `mps`, or `cuda`. MPS refuses to start if `PYTORCH_ENABLE_MPS_FALLBACK` is set because fallback can run work silently on the CPU. If the model does not run on MPS, set `"device": "cpu"`. |
| `"lora": {"rank": 16}` | Train small adapters instead of all encoder weights. Keep `train_encoder` false. Checkpoints still store the full merged weights. |

Run training, export, and validation in one call. The trainer opens the exported FP32 graph to
validate it:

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

`result.checkpoint_dir` holds the full checkpoint for [further training](#resume-or-continue-training).
The separate `inference_bundle` holds the ONNX FP32 model, tokenizer, configuration, and provenance.
It does not include training rows or checkpoint weights.

To export a checkpoint without training, call
`trainer.prepare(eval_data=..., validation_policy=..., output_dir=...)`. If export or validation
fails, you get no bundle to deploy. The saved checkpoint may remain for diagnosis.

### Choose and train a GLiNER2.5 model

Fastino's GLiNER2.5 models can replace Laya for classification and act or escalate scores.
Vis does not use them to extract entities or JSON. The small model uses the least memory and CPU.
Fastino trained the Decide models for classification. Test candidates on your held-out labels.

| Model ID | Text language | Fastino model | FP32 bundle size | Checkpoint size |
|---|---|---|---|---|
| `gliner2.5-small` | English | Small multi-task model | 293 MB | 263 MB |
| `gliner2.5-base` | English | Default multi-task model | 749 MB | 694 MB |
| `gliner2.5-decide` | English | Classification model | 1.75 GB | 1.80 GB |
| `gliner2.5-decide-1b` | English | Large classification model | 4.14 GB | 4.41 GB |
| `gliner2.5-multi` | Many languages | Multilingual multi-task model | 1.13 GB | 960 MB |
| `gliner2.5-multi-decide` | Many languages | Multilingual classification model | 1.13 GB | 998 MB |

Check the gateway and your training machine before you choose `gliner2.5-decide-1b`:

| Resource | Requirement or measurement |
| --- | --- |
| Gateway memory | Reserves about 6 GB. The default `VIS_DECISION_MEMORY_BUDGET_MB` of 8,192 MB fits this model alone. |
| Training RAM | Peaked at 23 GB with a batch size of 2. A larger batch needs more RAM. |
| FP32 export RAM | Peaked at 10 GB. |
| Free disk | At least 25 GB for the checkpoint, trained version, and upload archive. |
| Input | Up to 2,048 tokens per question. |
| Downloads | Each archive has three ordered parts smaller than the release asset limit. The downloader joins the parts automatically. It checks each part and the joined archive without changing precision. |

Download the pinned FP32 bundle for the gateway. If you plan to train, download the matching full
checkpoint too:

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

Each command prints the inference and checkpoint paths. `TrainingBundle.open` selects the family
from verified provenance. `TrainingBundle.fetch("<model>@<revision>", "cache")` downloads a pinned
checkpoint explicitly.

Use the same JSONL fields as Laya. Each row has `state`, `question`, `target`, and `action`. Keep the training and
held-out rows separate. Set both minimum accuracies in `policy.json` for your use case. In
`config.json`, use GLiNER settings such as
`{"epochs":1,"max_steps":100,"encoder_lr":0.00001,"task_lr":0.0005}`. Then run:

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

`progress` receives `training` events with `step`, `max_steps`, `epoch`, and `loss`. The first
event reports the start step without `epoch` or `loss`. Further events arrive at the first step,
about once per percent, and at the last step. An `epoch` of `0.5` is half a pass through the
training rows. The `checkpoint_saved`, `exporting`, and `validated` events follow.

In a new process, open `result.checkpoint_dir` with `TrainingBundle.open` to
[train again](#resume-or-continue-training) or export offline. To export without training, call
`trainer.prepare` on a full checkpoint with `eval_data`, `validation_policy`, and a new
`output_dir`. To publish with `Decisions.upload_model(result)` and use the new version, follow
[Publish explicitly and select a version](#publish-explicitly-and-select-a-version).

Do not use the weights for autonomous actions without representative held-out validation.

### Choose and train Decision 2.0

Test the two Decision 2.0 models from vLLM Semantic Router on your labels before you choose one.

| Model | Model ID | FP32 bundle download | Checkpoint download |
| --- | --- | --- | --- |
| Decision 2.0 Eos 0.8B | `decision2.0-eos-0.8b` | 1.76 GB | 1.52 GB |
| Decision 2.0 Kai 0.6B | `decision2.0-kai-0.6b` | 1.44 GB | 1.23 GB |

Decision 2.0 answers `choice`, `score`, and `noul`. It has no action head, so answers omit
`action`. Set your own rule for human review. `choice` needs 2 to 64 options and `score` needs
2 to 10 levels.

Like the publisher's runtime, Kai applies fixed offsets to the probabilities for a five-level
`score` question. Those offsets fit only the published weights. Kai versions that you train or
export from a checkpoint do not use them.

These measurements use an Apple M4 Max with 4 CPU threads:

| Resource | Eos | Kai |
| --- | --- | --- |
| Memory that the gateway reserves while the model is loaded | 4,312 MB | 4,096 MB |
| Time for a question of about 2,000 tokens | About 2 seconds | About 2 seconds |
| Time for a question of 8,192 tokens | About 8 seconds | About 17 seconds |
| Time for a question of 16,384 tokens | About 19 seconds | Above the token limit |
| Largest memory use of a question at the token limit | About 4.2 GB | About 3.3 GB |
| Peak RAM of local training with the default batch size of 1, FP32 export included | About 16 GB | About 12 GB |

- The default `VIS_DECISION_MEMORY_BUDGET_MB` of 8,192 MB fits one model. Set at least 8,408 MB to load both at once.
- The first question waits about 1.3 seconds for the model to load.
- A larger training batch needs more RAM.
- Keep at least 15 GB free for the checkpoint, trained version, and upload archive.

Download the FP32 bundle for the gateway and, if you plan to train, the full checkpoint. For Eos,
replace Kai's ID with `decision2.0-eos-0.8b`:

```bash
vis-agent decisions models download --model decision2.0-kai-0.6b
vis-agent decisions models download --model decision2.0-kai-0.6b --training
```

Use the GLiNER2.5 JSONL format and training settings. Decision 2.0 ignores `action`, so you can
omit it. For `noul`, set `target` to `0` for false or `1` for true. In `policy.json`, set only
`min_decision_accuracy`. The trainer rejects `min_action_accuracy`.

Call `Trainer.train` as in the GLiNER2.5 example or set `model_id` to
[train on the gateway](#train-on-the-gateway-instead). The validation report and job metrics give
`action_accuracy` as `null`.

### Choose and train D3

D3 (Decision 3.0) is a pair of decision models from vLLM Semantic Router. Each assigns a
probability to each option. Compare Edge, Lite, and Decision 2.0 on your own labels.

| Model | Model ID | FP32 bundle download | Checkpoint download |
| --- | --- | --- | --- |
| D3 Edge | `d3-edge` | 1.03 GB | 0.80 GB |
| D3 Lite | `d3-lite` | 1.56 GB | 1.20 GB |

D3 answers `choice`, `score`, and `noul` with the same fields as Decision 2.0, including no
`action` field. `choice` needs 1 to 64 options and `score` needs 2 to 10 distinct levels. For
`noul`, `criteria` can describe `false` and `true`.

Vis bundles only the text model. The upstream models also read images and videos. Vis runs D3 in
FP32 rather than the upstream BF16, so probabilities can differ in the third decimal place.

These measurements use an Apple M4 Max with 4 CPU threads:

| Resource | Edge | Lite |
| --- | --- | --- |
| Memory that the gateway reserves while the model is loaded | 4,096 MB | 4,308 MB |
| Time for a question of about 2,000 tokens | About 0.9 seconds | About 1.8 seconds |
| Time for a question of 16,384 tokens | About 13 seconds | About 19 seconds |
| Model load before the first question | About 6 seconds | About 10 seconds |
| Largest memory use of a question of 16,384 tokens | About 3.2 GB | About 4.2 GB |
| Peak RAM of local training of all weights, FP32 export included | About 7.6 GB | About 11.4 GB |
| Free disk for the checkpoint, a trained version, and its upload archive | At least 10 GB | At least 14 GB |

- The default `VIS_DECISION_MEMORY_BUDGET_MB` of 8,192 MB fits one model. Set at least 8,404 MB to load both at once.
- Memory per question grows linearly with question length and counts toward the reserved memory.
- The training peak uses short rows and the default batch size of 1. Longer rows and larger batches need more memory.
  LoRA and `max_input_tokens` reduce it.

Download the gateway bundle and, if you plan to train, the full checkpoint. For Lite, replace
Edge's ID with `d3-lite`. Pass the same ID as `model` when you [ask from Python](#ask-from-python).

```bash
vis-agent decisions models download --model d3-edge
vis-agent decisions models download --model d3-edge --training
```

The checkpoint holds the text weights and 255-way answer-code readout but not the image and video
encoder. Training raises the answer-code score for the `target` option. With `lora` in
`config.json`, training changes only small adapters. Each checkpoint merges them into the full
weights. Export still uses FP32.

Use vis-decisions 0.6.0 or newer. Follow Decision 2.0 for JSONL rows, `policy.json`, `null`
`action_accuracy`, and gateway training with `model_id`. Use GLiNER2.5 settings, for example
`{"max_steps":100,"encoder_lr":0.00001,"task_lr":0.0005,"lora":{"rank":16}}`. Set
`max_input_tokens` to at most 16,384.

### Resume or continue training

Set `checkpoint_steps` to save progress during a long run. Here are Laya and GLiNER examples:

```json
{"epochs":3,"learning_rate":0.00001,"max_steps":5000,"checkpoint_steps":500}
```

```json
{"epochs":3,"batch_size":8,"encoder_lr":0.00001,"task_lr":0.0005,"checkpoint_steps":500}
```

In these examples, `train` replaces `output_dir/checkpoint` every 500 steps and emits
`checkpoint_saved`. It writes the saved `steps`, planned `max_steps`, and `status` to
`output_dir/training_report.json`. A run can plan at most 100,000 steps.

If training fails or stops, open the last saved checkpoint and reuse the same rows and settings.
The same `TrainingBundle` and `Trainer` calls work for every family:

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

The first event reports the saved step. Training uses only the remaining examples, in the same
order. The optimizer starts over, as does GLiNER's learning rate warmup, so results may differ
from an uninterrupted run. You can change `checkpoint_steps` when you resume.

To continue on new labels, open the trained checkpoint and supply new rows. Different rows or
settings start at step 0 from saved weights. Both kinds of run record the start checkpoint as
`parent_revision` in `PROVENANCE.json`.

A partial checkpoint keeps a digest of its rows and settings, not the rows. If export or
validation fails, `output_dir` keeps the final checkpoint without inference files.

## Publish explicitly and select a version

Connect as in [Ask from Python](#ask-from-python). The gateway verifies the streamed inference
bundle and runs both heads when the model has them. It then registers an immutable `sha256-...` version without changing
any alias. Do not publish private checkpoints or training rows.

The gateway accepts one upload at a time. Both the SDK and the gateway limit the ZIP archive and
its extracted contents to 6,000,000,000 bytes each. Leave disk space for both copies.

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
`expected_current=...` to `activate_model`. If another caller updates the alias first, your call
returns a conflict without overwriting it. The immutable `ref` and the original
`laya-typed-decisions` baseline do not depend on aliases.

If an upload times out, call `get_model("sha256-" + archive_digest)` before you retry. The result
shows whether the gateway registered the version.

## Train on the gateway instead

Before you start a job, prepare the gateway:

1. Set `VIS_DECISION_TRAINING_PYTHON` to the Python 3.12 executable in the prepared vis-decisions environment.
   All families use this interpreter. The gateway does not download training dependencies.
2. Set `VIS_DECISION_TRAINING_DATA_ROOT` to a directory of approved JSONL and JSON files.
3. Download the model's pinned checkpoint with `--training`.

The API takes filenames from that directory, not client paths or raw uploads. Each dataset can
use at most 16 MiB. Each configuration or policy file can use at most 16 KiB. Only one job runs
at a time, for up to two hours by default. While the trainer holds the model budget, the gateway
refuses other decision inferences.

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

Laya is the default. For another family, use approved data, a GLiNER training configuration, and
an ID from the [GLiNER2.5](#choose-and-train-a-gliner2-5-model),
[Decision 2.0](#choose-and-train-decision-2-0), or [D3](#choose-and-train-d3) table. For example,
pass `model_id="gliner2.5-multi"`, `model_id="decision2.0-kai-0.6b"`, or `model_id="d3-edge"` to
`decisions.start_training(...)`. Job status includes `model_id`, the stage, progress, metrics, and the final `model_ref`.

The gateway stages the inputs and starts an isolated offline CPU worker. The worker saves a
private checkpoint and validates a new FP32 version. It uses one thread per physical core, or
per performance core on Apple silicon. To change the count, set `VIS_DECISION_TRAINING_THREADS`
to an integer from 1 to 1024.

To continue a completed or failed job, keep the job and pass its `job_id` as `source_job_id`. Use
the same `model_id`. The gateway rejects a resume across families. You cannot continue a
cancelled job.

With `checkpoint_steps`, a job that fails or times out keeps its last saved step. Start a new
job with the same data and settings to resume that step. Different inputs start at step 0 from
the saved weights.

Training does not change existing aliases or their selected versions. A quality failure,
interruption, or cancellation does not change existing versions. Review held-out metrics before
you call `activate_model` separately. A small sample cannot prove that the model is safe for your
domain or authorize autonomous actions.

## See also

- To connect with your gateway credentials, read [Python SDK](python-sdk.md).
- To declare the training extension for a project, read [Configuration](configuration.md).
- To open a session to train a model, read [Sessions](sessions.md).
- To secure the service, read [Running a gateway](gateway-service.md).
