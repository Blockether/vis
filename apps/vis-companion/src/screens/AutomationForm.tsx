import { useEditableRows } from './use-editable-rows';
import { FormLabel } from '@/components/ui/form-label';
import { useState, type ReactNode } from 'react';
import { DateTimeField } from '../components/Calendar';
import { Alert } from '@/components/ui/alert';
import { Button, CloseButton } from '@/components/ui/button';
import { Checkbox } from '@/components/ui/checkbox';
import { Input } from '@/components/ui/input';
import { ItemChoiceCell, ItemConfirm } from '@/components/ui/item';
import { Select } from '@/components/ui/select';
import { cn } from '@/lib/utils';
import { TrashIcon } from '../components/icons';
import {
  ANSWER_OPTIONS,
  FILTER_TEST_OPTIONS,
  FILTERS_MAX,
  NAME_MAX,
  RUN_EVENT_OPTIONS,
  SIGNATURE_OPTIONS,
  TARGET_OPTIONS,
  TRIGGER_CHOICES,
  TRIGGER_KIND_OPTIONS,
  TRIGGERS_MAX,
  UNIT_OPTIONS,
  automationDraft,
  automationInput,
  deliveryLabel,
  deviceTimeZone,
  NEW_FILTER,
  draftStepProblem,
  stepProblem,
  targetLabel,
  triggerDraft,
  triggerLabel,
  type AutomationDraft,
  type AutomationStep,
  type FilterDraft,
  type TriggerDraft,
} from '../lib/automations';
import type { AutomationsAutomation } from '../lib/wire.generated';

// Trigger kinds share the space in the automation header.
const AUTOMATION_TRIGGER_KIND_CLASS =
  'min-h-8 min-w-0 flex-1 truncate px-(--layout-xs) transition-colors focus-visible:outline-none focus-visible:ring-(length:--vis-focus-width) focus-visible:ring-inset focus-visible:ring-accent-edge disabled:opacity-(--vis-disabled-choice-opacity) motion-reduce:transition-none mouse:min-h-7';

// A wizard step keeps its box when it is unavailable.
const AUTOMATION_STEP_CLASS =
  'min-h-7 transition-colors disabled:opacity-(--vis-disabled-choice-opacity) motion-reduce:transition-none mouse:min-h-6';

/** Codes, paths and addresses: no automatic capitals or corrections. */
const CODE_INPUT = { autoCapitalize: 'none', autoCorrect: 'off', spellCheck: false } as const;

/**
 * THE FORM ASKS ONE QUESTION AT A TIME. One long form with every field made you
 * learn the whole automation model before you could start. The wizard first asks
 * what starts the automation, then shows only the fields of that answer.
 */
type Step = 'start' | AutomationStep | 'review';

const STEPS: { id: Step; label: string; question: string }[] = [
  { id: 'start', label: 'Start', question: 'What starts this automation?' },
  { id: 'when', label: 'When', question: 'When does it run?' },
  { id: 'task', label: 'Task', question: 'What does Vis do at each run?' },
  { id: 'place', label: 'Session', question: 'Where does it run?' },
  { id: 'answer', label: 'Answer', question: 'How does Vis answer?' },
  { id: 'review', label: 'Review', question: 'Check the automation.' },
];

const LAST = STEPS.length - 1;

/** A group of choices, one of which is the answer. */
function Choices({ label, children }: { label: string; children: ReactNode }) {
  return (
    <div
      role="group"
      aria-label={label}
      className="grid grid-cols-1 gap-(--layout-pixel) border border-edge-strong bg-edge"
    >
      {children}
    </div>
  );
}

function TriggerFields({
  trigger,
  label,
  isKindShown,
  isWebhookTaken,
  busy,
  onChange,
  onRemove,
}: {
  trigger: TriggerDraft;
  /** The accessible name of the group; the card shows no visible title. */
  label: string;
  /** A lone trigger takes its kind from the first step. */
  isKindShown: boolean;
  /** Another trigger is the one webhook trigger of this automation. */
  isWebhookTaken: boolean;
  busy: boolean;
  onChange: (fields: Partial<TriggerDraft>) => void;
  onRemove?: () => void;
}) {
  const filters = useEditableRows(trigger.filters);
  return (
    <div role="group" aria-label={label} className="space-y-(--layout-md) border border-edge-strong p-(--layout-md)">
      {(isKindShown || onRemove) && (
        // The kind is the card's own head: one segmented strip across the full width.
        <div className="-mx-(--layout-md) -mt-(--layout-md) flex items-stretch border-b border-edge-strong">
          {isKindShown && (
            <div
              role="radiogroup"
              aria-label={`${label} kind`}
              className="flex min-w-0 flex-1 face-app type-detail"
            >
              {TRIGGER_KIND_OPTIONS.map((option, index) => {
                const isOn = trigger.kind === option.value;
                return (
                  <Button
                    key={option.value}
                    variant="plain"
                    nativeClick
                    role="radio"
                    aria-checked={isOn}
                    disabled={busy || (option.value === 'webhook' && isWebhookTaken)}
                    onClick={() => !isOn && onChange({ kind: option.value })}
                    className={cn(
                      AUTOMATION_TRIGGER_KIND_CLASS,
                      index > 0 && 'border-l border-field-edge',
                      isOn
                        ? 'bg-accent text-accent-foreground'
                        : 'text-dialog-hint enabled:hover:text-white',
                    )}
                  >
                    {option.label}
                  </Button>
                );
              })}
            </div>
          )}
          {onRemove && (
            <span className="ml-auto grid w-9 shrink-0 place-items-center border-l border-edge mouse:w-8">
              <Button
                size="icon"
                aria-label={`Remove ${label.toLowerCase()}`}
                variant="remove"
                disabled={busy}
                onClick={onRemove}
              >
                <TrashIcon className="size-(--vis-icon-action)" />
              </Button>
            </span>
          )}
        </div>
      )}
      {trigger.kind === 'every' && (
        <div className="flex items-center gap-(--layout-gap) face-app type-detail">
          <span>Every</span>
          <span className="w-24 shrink-0">
            <Input
              aria-label={`${label} interval`}
              type="number"
              inputMode="numeric"
              min={1}
              step={1}
              value={trigger.count}
              disabled={busy}
              onChange={(event) => onChange({ count: event.target.value })}
            />
          </span>
          <Select
            aria-label={`${label} unit`}
            value={trigger.unit}
            disabled={busy}
            onValueChange={(unit) => onChange({ unit })}
            options={UNIT_OPTIONS}
            className="min-w-0 flex-1"
          />
        </div>
      )}
      {trigger.kind === 'cron' && (
        <>
          <FormLabel
            label="Cron expression"
            hint="Five fields: minute, hour, day of the month, month and day of the week. 0 9 * * 1-5 runs at 9:00 on weekdays."
          >
            <Input
              value={trigger.expression}
              disabled={busy}
              {...CODE_INPUT}
              onChange={(event) => onChange({ expression: event.target.value })}
            />
          </FormLabel>
          <FormLabel label="Time zone" hint="Leave it empty to use the time zone of the machine.">
            <Input
              value={trigger.timezone}
              placeholder="Europe/Warsaw"
              disabled={busy}
              {...CODE_INPUT}
              onChange={(event) => onChange({ timezone: event.target.value })}
            />
          </FormLabel>
        </>
      )}
      {trigger.kind === 'once' && (
        <FormLabel label="Date and time" hint="The time on this device.">
          <DateTimeField
            value={trigger.at}
            disabled={busy}
            isFutureOnly
            onValueChange={(at) => onChange({ at })}
          />
        </FormLabel>
      )}
      {trigger.kind === 'webhook' && (
        <>
          <Choices label={`${label} signature`}>
            {SIGNATURE_OPTIONS.map((option) => (
              <ItemChoiceCell
                key={option.value}
                title={option.label}
                sub={option.hint}
                selected={trigger.signature === option.value}
                disabled={busy}
                onClick={() => onChange({ signature: option.value })}
              />
            ))}
          </Choices>
          <FormLabel
            label="Events"
            hint="Event names with commas between them, for example pull_request, push. Leave it empty to accept every event."
          >
            <Input
              value={trigger.events}
              disabled={busy}
              {...CODE_INPUT}
              onChange={(event) => onChange({ events: event.target.value })}
            />
          </FormLabel>
          <div role="group" aria-label={`${label} payload filters`} className="space-y-(--layout-sm)">
            <p className="face-app type-caption text-dialog-hint">
              Payload filters: a run starts only when each filter matches. The field is a dot path in
              the JSON payload. Type "12" with quotes to compare the number as text.
            </p>
            {trigger.filters.map((filter, index) => {
              const name = `Filter ${index + 1}`;
              const update = (fields: Partial<FilterDraft>) =>
                onChange({
                  filters: trigger.filters.map((item, place) =>
                    place === index ? { ...item, ...fields } : item,
                  ),
                });
              return (
                <div
                  key={filters.keys[index]}
                  role="group"
                  aria-label={name}
                  className="flex flex-wrap items-center gap-(--layout-gap) face-app type-detail"
                >
                  <span className="min-w-0 flex-1 basis-32">
                    <Input
                      aria-label={`${name} field`}
                      value={filter.field}
                      placeholder="action"
                      disabled={busy}
                      {...CODE_INPUT}
                      onChange={(event) => update({ field: event.target.value })}
                    />
                  </span>
                  <Select
                    aria-label={`${name} test`}
                    value={filter.test}
                    disabled={busy}
                    onValueChange={(test) => update({ test })}
                    options={FILTER_TEST_OPTIONS}
                    className="w-32 shrink-0"
                  />
                  <span className="min-w-0 flex-1 basis-32">
                    <Input
                      aria-label={`${name} value`}
                      value={filter.value}
                      placeholder={filter.test === 'in' ? 'main, develop' : 'opened'}
                      disabled={busy}
                      {...CODE_INPUT}
                      onChange={(event) => update({ value: event.target.value })}
                    />
                  </span>
                  <Button
                    size="icon"
                    aria-label={`Remove ${name.toLowerCase()}`}
                    variant="remove"
                    disabled={busy}
                    onClick={() =>
                      onChange({ filters: filters.remove(index) })
                    }
                  >
                    <TrashIcon className="size-(--vis-icon-action)" />
                  </Button>
                </div>
              );
            })}
            {trigger.filters.length < FILTERS_MAX && (
              <Button
                type="button"
                variant="outline"
                disabled={busy}
                onClick={() => onChange({ filters: [...trigger.filters, NEW_FILTER] })}
              >
                Add filter
              </Button>
            )}
          </div>
          <p className="face-app type-caption text-dialog-hint">
            After you save, create the webhook secret and give the webhook address to the sender.
          </p>
        </>
      )}
    </div>
  );
}

/** One line of the review, with a way back to the step that sets it. */
function ReviewRow({
  label,
  busy,
  onChange,
  children,
}: {
  label: string;
  busy: boolean;
  onChange: () => void;
  children: ReactNode;
}) {
  return (
    <div className="flex items-start justify-between gap-(--layout-md) border-b border-edge py-(--layout-sm) last:border-b-0">
      <div className="min-w-0 space-y-(--layout-xs)">
        <dt className="face-app type-caption text-dialog-hint">{label}</dt>
        <dd className="whitespace-pre-wrap break-words face-app type-copy text-white">
          {children}
        </dd>
      </div>
      <Button
        type="button"
        variant="outline"
        size="inline"
        aria-label={`Change ${label.toLowerCase()}`}
        disabled={busy}
        onClick={onChange}
      >
        Change
      </Button>
    </div>
  );
}

const answerLabel = (draft: AutomationDraft) =>
  draft.answer === 'model'
    ? [draft.provider.trim(), draft.model.trim()].filter(Boolean).join(' · ')
    : (ANSWER_OPTIONS.find((option) => option.value === draft.answer)?.label ?? draft.answer);

type FormProps = {
  /** Null for a new automation. */
  automation: AutomationsAutomation | null;
  busy: boolean;
  onCancel: () => void;
  onSave: (draft: AutomationDraft) => void;
  /** Present for a saved automation. The review step then ends with a delete action. */
  onDelete?: () => void;
};

function useAutomationSteps({ automation, onCancel, onSave }: FormProps) {
  const isNew = !automation;
  const [initial] = useState(() => automationDraft(automation, Date.now(), deviceTimeZone()));
  const [draft, setDraft] = useState(initial);
  const triggers = useEditableRows(draft.triggers);
  // A saved automation opens on its review: every answer is there, with a way to each step.
  const [at, setAt] = useState(isNew ? 0 : LAST);
  // The furthest step that you can open. A new automation opens each step in turn.
  const [reached, setReached] = useState(isNew ? 0 : LAST);
  const [problem, setProblem] = useState<string | null>(null);
  const [isCancelAsked, setIsCancelAsked] = useState(false);
  const [isDeleteAsked, setIsDeleteAsked] = useState(false);
  const step = STEPS[at];
  const change = (fields: Partial<AutomationDraft>) =>
    setDraft((current) => ({ ...current, ...fields }));
  const changeTrigger = (index: number, fields: Partial<TriggerDraft>) =>
    setDraft((current) => ({
      ...current,
      triggers: current.triggers.map((trigger, place) =>
        place === index ? { ...trigger, ...fields } : trigger,
      ),
    }));
  const go = (next: number) => {
    setProblem(null);
    setAt(next);
    setReached((current) => Math.max(current, next));
  };
  const goTo = (id: Step) => go(STEPS.findIndex((item) => item.id === id));
  const next = () => {
    const found = step.id === 'start' || step.id === 'review' ? null : stepProblem(step.id, draft);
    setProblem(found);
    if (!found) go(Math.min(at + 1, LAST));
  };
  const submit = () => {
    const found = draftStepProblem(draft);
    if (found) {
      goTo(found.step);
      setProblem(found.problem);
      return;
    }
    setProblem(null);
    onSave(draft);
  };
  const title = automation ? `Edit ${automation.name}` : 'New automation';
  const webhookAt = draft.triggers.findIndex((trigger) => trigger.kind === 'webhook');
  const first = draft.triggers[0];
  const input = step.id === 'review' ? automationInput(draft) : null;
  const isSaveShown = !isNew || at === LAST;
  // The first choice of a new automation moves on by itself, so that step has no actions.
  const isFooterShown = !isNew || at > 0;
  const isChanged = JSON.stringify(draft) !== JSON.stringify(initial);
  const cancel = () => (isChanged ? setIsCancelAsked(true) : onCancel());
  const question =
    step.id === 'when' && first?.kind === 'webhook' ? 'Which webhook starts it?' : step.question;
  return {
    isNew, draft, triggers, at, reached, problem, isCancelAsked, setIsCancelAsked,
    isDeleteAsked, setIsDeleteAsked, step, change, changeTrigger, go, goTo, next, submit,
    title, webhookAt, first, input, isSaveShown, isFooterShown, cancel, question,
  };
}

type Wizard = ReturnType<typeof useAutomationSteps>;
type StepProps = { wizard: Wizard; busy: boolean };

function StartStep({ wizard, busy }: StepProps) {
  const { first, webhookAt, changeTrigger, isNew, go, at } = wizard;
  if (!first) return null;
  return (
    <Choices label="What starts it">
      {TRIGGER_CHOICES.map((choice) => (
        <ItemChoiceCell
          key={choice.value}
          title={choice.label}
          sub={choice.hint}
          selected={first.kind === choice.value}
          disabled={busy || (choice.value === 'webhook' && webhookAt > 0)}
          onClick={() => {
            changeTrigger(0, { kind: choice.value });
            if (isNew) go(at + 1);
          }}
        />
      ))}
    </Choices>
  );
}

function TriggerStep({ wizard, busy }: StepProps) {
  const { draft, triggers, webhookAt, change, changeTrigger } = wizard;
  return (
    <>
      {draft.triggers.map((trigger, index) => {
        const isMany = draft.triggers.length > 1;
        const card = (
          <TriggerFields
            key={triggers.keys[index]}
            trigger={trigger}
            label={isMany ? `Trigger ${index + 1}` : 'Trigger'}
            // Several triggers each name their own kind; any one of them can go.
            isKindShown={isMany}
            isWebhookTaken={webhookAt >= 0 && webhookAt !== index}
            busy={busy}
            onChange={(fields) => changeTrigger(index, fields)}
            onRemove={
              isMany
                ? () => change({ triggers: triggers.remove(index) })
                : undefined
            }
          />
        );
        // Several cards read as an ordered list: a small caption over each card's
        // top-left corner keeps both edges of the cards in line.
        return isMany ? (
          <div key={triggers.keys[index]} className="space-y-(--layout-xs)">
            <p aria-hidden className="face-app type-caption emphasis-strong text-dialog-hint">
              {index + 1} / {draft.triggers.length}
            </p>
            {card}
          </div>
        ) : (
          card
        );
      })}
      {draft.triggers.length < TRIGGERS_MAX && (
        <Button
          type="button"
          variant="outline"
          disabled={busy}
          onClick={() =>
            change({
              triggers: [...draft.triggers, triggerDraft(null, Date.now(), deviceTimeZone())],
            })
          }
        >
          Add trigger
        </Button>
      )}
    </>
  );
}

function TaskStep({ wizard, busy }: StepProps) {
  const { draft, change } = wizard;
  return (
    <>
      <FormLabel label="Name" hint="Lists and phone alerts show this name.">
        <Input
          value={draft.name}
          maxLength={NAME_MAX}
          disabled={busy}
          onChange={(event) => change({ name: event.target.value })}
        />
      </FormLabel>
      <FormLabel
        label="Prompt"
        hint="Vis gets this request at each run. With a webhook, {pull_request.title} inserts a value from the payload."
      >
        <Input multiline
          value={draft.prompt}
          rows={6}
          disabled={busy}
          className="min-h-32"
          onChange={(event) => change({ prompt: event.target.value })}
        />
      </FormLabel>
    </>
  );
}

function PlaceStep({ wizard, busy }: StepProps) {
  const { draft, change } = wizard;
  return (
    <>
      <Choices label="Session">
        {TARGET_OPTIONS.map((option) => (
          <ItemChoiceCell
            key={option.value}
            title={option.label}
            sub={option.hint}
            selected={draft.target === option.value}
            disabled={busy}
            onClick={() => change({ target: option.value })}
          />
        ))}
      </Choices>
      {draft.target === 'session' ? (
        <FormLabel
          label="Session ID"
          hint="In the session, open Session actions and select Copy session id."
        >
          <Input
            value={draft.sessionId}
            disabled={busy}
            {...CODE_INPUT}
            onChange={(event) => change({ sessionId: event.target.value })}
          />
        </FormLabel>
      ) : (
        <FormLabel label="Folder" hint="A folder on the machine, or empty for the default folder.">
          <Input
            value={draft.root}
            placeholder="/home/me/project"
            disabled={busy}
            {...CODE_INPUT}
            onChange={(event) => change({ root: event.target.value })}
          />
        </FormLabel>
      )}
    </>
  );
}

function AnswerStep({ wizard, busy }: StepProps) {
  const { draft, change } = wizard;
  return (
    <>
      <Choices label="Model">
        {ANSWER_OPTIONS.map((option) => (
          <ItemChoiceCell
            key={option.value}
            title={option.label}
            sub={option.hint}
            selected={draft.answer === option.value}
            disabled={busy}
            onClick={() => change({ answer: option.value })}
          />
        ))}
      </Choices>
      {draft.answer === 'model' && (
        <>
          <FormLabel label="Model name">
            <Input
              value={draft.model}
              disabled={busy}
              {...CODE_INPUT}
              onChange={(event) => change({ model: event.target.value })}
            />
          </FormLabel>
          <FormLabel label="Provider" hint="Optional. Leave it empty to let the machine choose.">
            <Input
              value={draft.provider}
              disabled={busy}
              {...CODE_INPUT}
              onChange={(event) => change({ provider: event.target.value })}
            />
          </FormLabel>
        </>
      )}
      <Checkbox checked={draft.push} disabled={busy} onCheckedChange={(checked) => change({ push: checked })}>
        Phone alert for each run
      </Checkbox>
      <FormLabel
        label="Callback address"
        hint="Optional. Vis sends each run event to this address and signs it with the callback secret. Create the secret after you save."
      >
        <Input
          type="url"
          inputMode="url"
          value={draft.callbackUrl}
          placeholder="https://gateway.example.com/results"
          disabled={busy}
          {...CODE_INPUT}
          onChange={(event) => change({ callbackUrl: event.target.value })}
        />
      </FormLabel>
      {draft.callbackUrl.trim() && (
        <FormLabel label="Callback events">
          <Select
            aria-label="Callback events"
            value={draft.callbackEvents}
            noneLabel="All run events"
            disabled={busy}
            onValueChange={(callbackEvents) => change({ callbackEvents })}
            options={RUN_EVENT_OPTIONS}
          />
        </FormLabel>
      )}
    </>
  );
}

function ReviewStep({ wizard, busy, automation, onDelete }: StepProps & Pick<FormProps, 'automation' | 'onDelete'>) {
  const { draft, input, goTo, isDeleteAsked, setIsDeleteAsked } = wizard;
  if (!input) return null;
  return (
    <>
      <dl aria-label="Review" className="border border-edge-strong px-(--layout-md)">
        <ReviewRow label="When it runs" busy={busy} onChange={() => goTo('when')}>
          {input.triggers.map((trigger) => triggerLabel(trigger)).join('\n')}
        </ReviewRow>
        <ReviewRow label="Name" busy={busy} onChange={() => goTo('task')}>
          {input.name || '—'}
        </ReviewRow>
        <ReviewRow label="Prompt" busy={busy} onChange={() => goTo('task')}>
          {input.prompt.trim() || '—'}
        </ReviewRow>
        <ReviewRow label="Session" busy={busy} onChange={() => goTo('place')}>
          {targetLabel(input.target)}
        </ReviewRow>
        <ReviewRow label="Model" busy={busy} onChange={() => goTo('answer')}>
          {answerLabel(draft) || '—'}
        </ReviewRow>
        <ReviewRow label="Results" busy={busy} onChange={() => goTo('answer')}>
          {input.delivery ? deliveryLabel(input.delivery) : '—'}
        </ReviewRow>
      </dl>
      {automation && onDelete &&
        (isDeleteAsked ? (
          <ItemConfirm
            question={`Delete ${automation.name}?`}
            keepLabel="Keep automation"
            confirmLabel={busy ? 'Deleting...' : 'Delete'}
            isBusy={busy}
            onKeep={() => setIsDeleteAsked(false)}
            onConfirm={onDelete}
          />
        ) : (
          <Button
            type="button"
            variant="destructive"
            className="w-full"
            disabled={busy}
            onClick={() => setIsDeleteAsked(true)}
          >
            Delete automation
          </Button>
        ))}
    </>
  );
}

function StepActions({ wizard, busy, onCancel }: StepProps & Pick<FormProps, 'onCancel'>) {
  const { at, isNew, go, isSaveShown, isFooterShown, isCancelAsked, setIsCancelAsked } = wizard;
  if (isCancelAsked) return (
    <ItemConfirm
      question={isNew ? 'Discard this automation?' : 'Discard your changes?'}
      keepLabel="Keep editing"
      confirmLabel="Discard"
      onKeep={() => setIsCancelAsked(false)}
      onConfirm={onCancel}
    />
  );
  if (!isFooterShown) return null;
  return (
    <div
      role="group"
      aria-label="Step actions"
      className="flex shrink-0 items-center gap-(--layout-md) border-t border-edge-strong p-(--layout-md)"
    >
      {at > 0 && (
        <Button type="button" variant="outline" disabled={busy} onClick={() => go(at - 1)}>
          Back
        </Button>
      )}
      <Button type="submit" disabled={busy} className="ml-auto">
        {isSaveShown
          ? !isNew
            ? 'Save automation'
            : 'Create automation'
          : `Next: ${STEPS[at + 1].label}`}
      </Button>
    </div>
  );
}

/** Create an automation step by step, or edit a saved one. The caller sends the request. */
export function AutomationForm(props: FormProps) {
  const { automation, busy, onDelete, onCancel } = props;
  const wizard = useAutomationSteps(props);
  const { step, title, go, at, reached, problem, question, cancel, submit, next, isSaveShown } = wizard;
  return (
    <form
      aria-label={title}
      noValidate
      className="flex min-h-0 flex-1 flex-col"
      onSubmit={(event) => {
        event.preventDefault();
        if (isSaveShown) submit();
        else next();
      }}
    >
      <div className="flex shrink-0 items-center justify-between gap-(--layout-md) border-b border-edge-strong px-(--layout-md) py-(--layout-sm)">
        <h2 className="min-w-0 break-words face-app type-copy emphasis-heading text-white">{title}</h2>
        <CloseButton className="text-cancel" aria-label="Cancel" disabled={busy} onClick={cancel} />
      </div>
      <ol
        aria-label="Steps"
        className="flex shrink-0 justify-between gap-x-(--layout-control) overflow-x-auto whitespace-nowrap border-b border-edge-strong px-(--layout-md) face-app type-caption [scrollbar-width:none]"
      >
        {STEPS.map((item, index) => (
          <li key={item.id}>
            <Button
              variant="plain"
              nativeClick
              aria-current={index === at ? 'step' : undefined}
              disabled={busy || index > reached}
              onClick={() => go(index)}
              className={cn(
                AUTOMATION_STEP_CLASS,
                index === at ? 'text-accent-ink' : 'text-dialog-hint enabled:hover:text-white',
              )}
            >
              {`${index + 1}. ${item.label}`}
            </Button>
          </li>
        ))}
      </ol>
      <div className="min-h-0 flex-1 space-y-(--layout-lg) overflow-y-auto p-(--layout-md)">
        <h3 className="face-app type-detail emphasis-strong text-white">{question}</h3>
        {problem && <Alert variant="destructive">{problem}</Alert>}
        {step.id === 'start' && <StartStep wizard={wizard} busy={busy} />}
        {step.id === 'when' && <TriggerStep wizard={wizard} busy={busy} />}
        {step.id === 'task' && <TaskStep wizard={wizard} busy={busy} />}
        {step.id === 'place' && <PlaceStep wizard={wizard} busy={busy} />}
        {step.id === 'answer' && <AnswerStep wizard={wizard} busy={busy} />}
        {step.id === 'review' && (
          <ReviewStep wizard={wizard} busy={busy} automation={automation} onDelete={onDelete} />
        )}
      </div>
      <StepActions wizard={wizard} busy={busy} onCancel={onCancel} />
    </form>
  );
}
