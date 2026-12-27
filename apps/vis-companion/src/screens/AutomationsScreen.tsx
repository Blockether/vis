import { useEffect, useState, type ReactNode } from 'react';
import type { GatewayClient } from '../lib/gateway';
import { timeLabel } from '../lib/fleet';
import {
  automationInput,
  automationPatch,
  automationSummary,
  deliveryLabel,
  runMillis,
  runReason,
  targetLabel,
  triggerLabel,
  wordLabel,
  type AutomationDraft,
} from '../lib/automations';
import type {
  AutomationsAutomation,
  AutomationsList,
  AutomationsRun,
  AutomationsSecretCreated,
  AutomationsSecretKind,
} from '../lib/wire.generated';
import { Alert } from '@/components/ui/alert';
import { CopyButton } from '@/components/ui/copy-button';
import { ItemConfirm, Item } from '@/components/ui/item';
import { Button } from '@/components/ui/button';
import { Text } from '@/components/ui/text';
import {
  AutomationsIcon,
  ChevronIcon,
  CircleAlertIcon,
  CircleCheckIcon,
  CircleDashedIcon,
  CircleDotIcon,
  CircleSlashIcon,
  CircleXIcon,
  FastIcon,
  PauseIcon,
  PencilIcon,
  PlayIcon,
} from '../components/icons';
import { AutomationForm } from './AutomationForm';

export type AutomationsClient = Pick<
  GatewayClient,
  | 'automations'
  | 'isAutomationsAvailable'
  | 'createAutomation'
  | 'automationRuns'
  | 'updateAutomation'
  | 'runAutomation'
  | 'createAutomationSecret'
  | 'deleteAutomation'
>;

const message = (error: unknown) =>
  error instanceof Error ? error.message : 'Automations could not complete this request.';

/** The open form: a null id creates an automation. The settings band owns it. */
export type AutomationsForm = { id: string | null } | null;

function findAutomation(list: AutomationsList | null, id?: string | null) {
  return list?.automations.find((item) => item.id === id) ?? null;
}

/** Production workflow; stories and tests replace only the authenticated gateway boundary. */
export function AutomationsBoard({
  client,
  gatewayUrl,
  form,
  onForm,
}: {
  client: AutomationsClient;
  /** The address this app uses for the machine; it completes the webhook path. */
  gatewayUrl?: string;
  form: AutomationsForm;
  onForm: (form: AutomationsForm) => void;
}) {
  const [list, setList] = useState<AutomationsList | null>(null);
  const [selectedId, setSelectedId] = useState<string | null>(null);
  const [busy, setBusy] = useState(false);
  const [pendingEnabled, setPendingEnabled] = useState<boolean | null>(null);
  const [error, setError] = useState<string | null>(null);
  const [notice, setNotice] = useState<string | null>(null);
  const [revision, setRevision] = useState(0);

  useEffect(() => {
    const controller = new AbortController();
    void client
      .automations(controller.signal)
      .then((next) => {
        if (!controller.signal.aborted) setList(next);
      })
      .catch((reason) => {
        if (!controller.signal.aborted) setError(message(reason));
      });
    return () => controller.abort();
  }, [client, revision]);

  const run = async (action: () => Promise<void>) => {
    setBusy(true);
    setError(null);
    setNotice(null);
    try {
      await action();
    } catch (reason) {
      setError(message(reason));
    }
    setBusy(false);
  };
  const refresh = () => {
    setError(null);
    setRevision((value) => value + 1);
  };
  const open = (id: string | null) => {
    setSelectedId(id);
    setError(null);
    setNotice(null);
  };
  const selected = findAutomation(list, selectedId);
  const editing = findAutomation(list, form?.id);
  const edit = (id: string | null) => {
    onForm({ id });
    setError(null);
    setNotice(null);
  };
  const keep = (automation: AutomationsAutomation) =>
    setList(
      (current) =>
        current && {
          ...current,
          automations: current.automations.some((item) => item.id === automation.id)
            ? current.automations.map((item) => (item.id === automation.id ? automation : item))
            : [...current.automations, automation],
        },
    );
  const toggleEnabled = (automation: AutomationsAutomation) =>
    void run(async () => {
      const enabled = !automation.enabled;
      setPendingEnabled(enabled);
      const saved = await client.updateAutomation(automation.id, { enabled })
        .finally(() => setPendingEnabled(null));
      keep(saved);
      setNotice(saved.enabled ? 'Automation resumed.' : 'Automation paused.');
      refresh();
    });
  const save = (draft: AutomationDraft) =>
    void run(async () => {
      if (editing) {
        const changes = automationPatch(draft, editing);
        const isChanged = Object.keys(changes).length > 0;
        if (isChanged) keep(await client.updateAutomation(editing.id, changes));
        onForm(null);
        setNotice(isChanged ? 'Automation saved.' : 'No changes to save.');
        if (!isChanged) return;
      } else {
        const created = await client.createAutomation(automationInput(draft));
        keep(created);
        onForm(null);
        setSelectedId(created.id);
        setNotice(
          created.webhook
            ? 'Automation created. Create the webhook secret, then give the webhook address to the sender.'
            : 'Automation created.',
        );
      }
      refresh();
    });
  const remove = (automation: AutomationsAutomation) =>
    void run(async () => {
      await client.deleteAutomation(automation.id);
      onForm(null);
      setSelectedId(null);
      setNotice('Automation deleted.');
      refresh();
    });

  return (
    <div className="flex min-h-0 flex-1 flex-col">
      {error && (
        <div className="px-(--layout-gutter) pt-(--layout-md)">
          <Alert variant="destructive">{error}</Alert>
        </div>
      )}
      {notice && (
        <div className="px-(--layout-gutter) pt-(--layout-md)">
          <Alert variant="success">{notice}</Alert>
        </div>
      )}
      {form && (!form.id || editing) ? (
        <AutomationForm
          key={form.id ?? 'new'}
          automation={editing}
          busy={busy}
          onCancel={() => {
            onForm(null);
            setError(null);
          }}
          onSave={save}
          onDelete={editing ? () => remove(editing) : undefined}
        />
      ) : selected ? (
        <AutomationDetail
          key={selected.id}
          automation={selected}
          client={client}
          gatewayUrl={gatewayUrl}
          busy={busy}
          pendingEnabled={pendingEnabled}
          onToggleEnabled={() => toggleEnabled(selected)}
          refreshKey={revision}
          run={run}
          onBack={() => open(null)}
          onEdit={() => edit(selected.id)}
          onDelete={() => remove(selected)}
          onChanged={refresh}
          onNotice={setNotice}
        />
      ) : (
        // Rules only between rows: the band and the column draw the rules at its edges.
        <div className="min-h-0 flex-1 divide-y divide-edge overflow-y-auto" aria-busy={!list && !error}>
          {list?.automations.length === 0 && (
            <p className="py-(--layout-lg) text-center">
              <Text variant="description">No automations on this machine.</Text>
            </p>
          )}
          {list?.automations.map((automation) => (
            // The row opens the details. Edit opens the form at once.
            <div key={automation.id} className="flex items-center pr-(--layout-gutter)">
              <Item
                className="min-w-0 flex-1"
                disabled={busy}
                onClick={() => open(automation.id)}
              >
                {automation.enabled ? <AutomationsIcon /> : <PauseIcon />}
                <span className="min-w-0 flex-1">
                  <Text variant="label" className="block break-words">
                    {automation.name}
                  </Text>
                  <Text variant="meta" className="block">
                    {automationSummary(automation)}
                  </Text>
                </span>
              </Item>
              {/* The extension owns the definition, so the row has no Edit. */}
              {!automation.owner && (
                <Button
                  size="icon"
                  variant="outline"
                  aria-label={`Edit ${automation.name}`}
                  title="Edit"
                  disabled={busy}
                  onClick={() => edit(automation.id)}
                >
                  <PencilIcon />
                </Button>
              )}
            </div>
          ))}
          {!list && error && (
            <div className="p-(--layout-md)">
              <Button variant="meta-picker" disabled={busy} onClick={refresh}>
                Retry
              </Button>
            </div>
          )}
        </div>
      )}
    </div>
  );
}

function RunStatusIcon({ status }: { status: string }) {
  switch (status) {
    case 'completed':
      return <CircleCheckIcon />;
    case 'failed':
      return <CircleXIcon />;
    case 'running':
      return <CircleDotIcon />;
    case 'queued':
      return <CircleDashedIcon />;
    case 'cancelled':
    case 'skipped':
      return <CircleSlashIcon />;
    default:
      return <CircleAlertIcon />;
  }
}

function Fact({ label, children }: { label: string; children: ReactNode }) {
  return (
    <>
      <dt className="text-dialog-hint">{label}</dt>
      <dd className="min-w-0 break-words text-white">{children}</dd>
    </>
  );
}

function modelLabel(automation: AutomationsAutomation): string {
  if (automation.owner) return 'None. The run calls the extension.';
  if (automation.deliver_only) return 'None. The run sends the prompt as the answer.';
  if (!automation.model) return 'Machine default';
  return [automation.model.provider, automation.model.model].filter(Boolean).join(' · ');
}

type DetailProps = {
  automation: AutomationsAutomation;
  client: AutomationsClient;
  gatewayUrl?: string;
  busy: boolean;
  pendingEnabled: boolean | null;
  onToggleEnabled: () => void;
  refreshKey: number;
  run: (action: () => Promise<void>) => Promise<void>;
  onBack: () => void;
  onEdit: () => void;
  /** Only an automation of an extension deletes here; the others delete from their form. */
  onDelete: () => void;
  onChanged: () => void;
  onNotice: (text: string) => void;
};

function AutomationHeader({ automation, pendingEnabled, onBack, busy, run, client,
  onNotice, onChanged, onEdit, onToggleEnabled }: DetailProps) {
  const owner = automation.owner;
  const shownEnabled = pendingEnabled ?? automation.enabled;
  return (
    <div className="flex items-start gap-(--layout-gap)">
      <Button size="icon" aria-label="Back to automations" variant="outline" disabled={busy} onClick={onBack}>
        <ChevronIcon back className="size-(--vis-icon-action)" />
      </Button>
      <div className="min-w-0 flex-1 space-y-(--layout-xs) pt-(--layout-compact) mouse:pt-(--layout-xs)">
        <p role="status" className="face-app type-detail text-dialog-hint">
          {pendingEnabled === null
            ? (automation.enabled ? 'On' : 'Paused')
            : (pendingEnabled ? 'Resuming…' : 'Pausing…')} · {automation.id}
        </p>
        <h2 className="break-words face-app type-copy emphasis-heading text-white">
          {automation.name}
        </h2>
      </div>
      <div role="group" aria-label="Automation actions" className="flex shrink-0 items-center icon-row">
        <Button
          size="icon"
          aria-label="Run now"
          variant="default"
          disabled={busy}
          onClick={() =>
            void run(async () => {
              await client.runAutomation(automation.id);
              onNotice('Run started. The answer goes to the target session.');
              onChanged();
            })
          }
        >
          <FastIcon />
        </Button>
        {!owner && (
          <Button size="icon" variant="outline" aria-label="Edit" disabled={busy} onClick={onEdit}>
            <PencilIcon />
          </Button>
        )}
        <Button
          size="icon"
          variant="outline"
          aria-label={shownEnabled ? 'Pause' : 'Resume'}
          aria-busy={pendingEnabled !== null}
          disabled={busy}
          onClick={onToggleEnabled}
        >
          {shownEnabled ? <PauseIcon /> : <PlayIcon />}
        </Button>
      </div>
    </div>
  );
}

function AutomationFacts({ automation, gatewayUrl, pendingEnabled }: DetailProps) {
  const owner = automation.owner;
  const webhookUrl = automation.webhook
    ? `${gatewayUrl?.replace(/\/+$/, '') ?? ''}${automation.webhook.path}`
    : null;
  return (
    <>
      <dl className="grid grid-cols-[auto_minmax(0,1fr)] gap-x-(--layout-lg) gap-y-(--layout-gap) face-app type-detail">
        {owner && (
          <Fact label="Owner">
            From extension {owner.extension} · key {owner.key}
          </Fact>
        )}
        <Fact label="Triggers">
          {automation.triggers.map((trigger) => triggerLabel(trigger)).join(', ')}
        </Fact>
        <Fact label="Next run">
          {pendingEnabled !== null
            ? 'Pending update'
            : automation.enabled && automation.next_run_at
              ? timeLabel(automation.next_run_at)
              : 'Not scheduled'}
        </Fact>
        <Fact label="Target">{targetLabel(automation.target)}</Fact>
        <Fact label="Delivery">{deliveryLabel(automation.delivery)}</Fact>
        <Fact label="Model">{modelLabel(automation)}</Fact>
        {webhookUrl && (
          <Fact label="Webhook">
            <span className="flex items-start gap-(--layout-gap)">
              <span className="min-w-0 flex-1 break-all">{webhookUrl}</span>
              <CopyButton value={webhookUrl} label="Copy webhook address" />
            </span>
          </Fact>
        )}
      </dl>
      {webhookUrl && (
        <p className="face-app type-caption text-dialog-hint">
          The sender must reach this address. Sign each request with the webhook secret.
        </p>
      )}
    </>
  );
}

function RecentRuns({ client, automation, refreshKey }: DetailProps) {
  const [runs, setRuns] = useState<AutomationsRun[] | null>(null);
  const [runsError, setRunsError] = useState<string | null>(null);

  useEffect(() => {
    const controller = new AbortController();
    void client
      .automationRuns(automation.id, controller.signal)
      .then((next) => {
        if (controller.signal.aborted) return;
        setRuns(next.runs);
        setRunsError(null);
      })
      .catch((reason) => {
        if (!controller.signal.aborted) setRunsError(message(reason));
      });
    return () => controller.abort();
  }, [client, automation.id, refreshKey]);
  return (
    <section className="space-y-(--layout-sm)">
      <h3 className="face-app type-detail emphasis-strong text-white">Recent runs</h3>
      {runsError && <Alert variant="destructive">{runsError}</Alert>}
      {!runs && !runsError && (
        <Text as="p" variant="description" role="status" className="py-(--layout-lg) text-center">Loading runs…</Text>
      )}
      {runs?.length === 0 && <Text as="p" variant="description" className="py-(--layout-lg) text-center">No runs yet.</Text>}
      {runs && runs.length > 0 && (
        <ul className="border-t border-edge-strong">
          {runs.map((item) => (
            <li
              key={item.id}
              className="flex items-start gap-(--layout-gap) border-b border-edge py-(--layout-sm) face-app type-detail"
            >
              <RunStatusIcon status={item.status} />
              <span className="min-w-0 flex-1">
                <span className="block text-white">
                  {[
                    wordLabel(item.status),
                    wordLabel(item.trigger),
                    timeLabel(runMillis(item)),
                    item.is_silent ? 'Silent' : null,
                  ]
                    .filter(Boolean)
                    .join(' · ')}
                </span>
                {runReason(item) && (
                  <span className="block break-words text-dialog-hint">{runReason(item)}</span>
                )}
              </span>
            </li>
          ))}
        </ul>
      )}
    </section>
  );
}

function AutomationDetail(props: DetailProps) {
  const { automation, client, busy, run, onDelete, onChanged } = props;
  const owner = automation.owner;
  const [isDeleteAsked, setIsDeleteAsked] = useState(false);
  const [replacing, setReplacing] = useState<AutomationsSecretKind | null>(null);
  const [secret, setSecret] = useState<AutomationsSecretCreated | null>(null);

  const secretKinds: AutomationsSecretKind[] = [
    ...(automation.webhook ? (['webhook'] as const) : []),
    ...(automation.delivery.callback ? (['callback'] as const) : []),
  ];
  const createSecret = (kind: AutomationsSecretKind) =>
    void run(async () => {
      setSecret(await client.createAutomationSecret(automation.id, kind));
      setReplacing(null);
      onChanged();
    });

  return (
    <div className="flex min-h-0 flex-1 flex-col">
      <div className="min-h-0 flex-1 space-y-(--layout-lg) overflow-y-auto px-(--layout-gutter) py-(--layout-md)">
        <AutomationHeader {...props} />
        {replacing && (
          <div className="space-y-(--layout-md)">
            <Alert variant="warning">
              {`The current ${replacing} secret stops working at once. Update every ${replacing === 'webhook' ? 'sender' : 'receiver'} that uses it.`}
            </Alert>
            <div className="flex flex-wrap gap-(--layout-md)">
              <Button variant="destructive" disabled={busy} onClick={() => createSecret(replacing)}>
                Replace {replacing} secret now
              </Button>
              <Button variant="outline" disabled={busy} onClick={() => setReplacing(null)}>
                Keep current secret
              </Button>
            </div>
          </div>
        )}
        {secret && (
          <div className="space-y-(--layout-md)">
            <Alert variant="warning" title={`New ${secret.kind} secret`}>
              Copy this secret now. Vis does not show it again.
            </Alert>
            <div className="flex items-start gap-(--layout-gap)">
              <code className="min-w-0 flex-1 select-all break-all face-app type-copy text-white">
                {secret.secret}
              </code>
              <CopyButton value={secret.secret} label={`Copy ${secret.kind} secret`} />
            </div>
            <Button variant="outline" onClick={() => setSecret(null)}>
              Hide secret
            </Button>
          </div>
        )}
        <AutomationFacts {...props} />
        {secretKinds.length > 0 && (
          <div className="flex flex-wrap gap-(--layout-md)">
            {secretKinds.map((kind) => (
              <Button
                key={kind}
                variant="outline"
                disabled={busy}
                onClick={() => (automation.secrets[kind] ? setReplacing(kind) : createSecret(kind))}
              >
                {automation.secrets[kind] ? 'Replace' : 'Create'} {kind} secret
              </Button>
            ))}
          </div>
        )}
        {owner && (
          <Text as="p" variant="description">Edit the extension to change this automation.</Text>
        )}
        <section className="space-y-(--layout-sm)">
          <h3 className="face-app type-detail emphasis-strong text-white">{owner ? 'Task' : 'Prompt'}</h3>
          <pre className="whitespace-pre-wrap break-words face-app type-copy text-white">
            {automation.prompt}
          </pre>
        </section>
        <RecentRuns {...props} />
        {owner &&
          (isDeleteAsked ? (
            <ItemConfirm
              question={`Delete ${automation.name}?`}
              cost={`The automation comes back when the extension ${owner.extension} loads again. Pause it to stop its runs.`}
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
      </div>
    </div>
  );
}
