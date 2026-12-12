import { useCallback, useEffect, useMemo, useState } from 'react';

import type { GatewayClient } from '../lib/gateway';
import {
  attemptStep,
  auditedLabel,
  auditorRoom,
  day,
  audiencesOf,
  decisionsAbout,
  filterParts,
  formatTokens,
  groupParts,
  openDecisions,
  ownerKind,
  ownerName,
  OWNER_TONE,
  pickedOrFirst,
  pickVariant,
  PROMPT_AUDIT_VERDICTS,
  runAuditStep,
  runtimesOf,
  sendIds,
  sentNotice,
  statusTally,
  type PromptAuditDecision,
  type PromptAuditFilter,
  type PromptAuditGroup,
  type PromptAuditPart,
  type PromptAuditState,
  type PromptAuditStatus,
  type PromptAuditVariant,
  type PromptAuditVerdict,
} from '../lib/prompt-audit';
import { cn } from '../lib/utils';
import { PromptAuditChat } from './PromptAuditChat';
import { Button } from './ui/button';
import { Checkbox } from './ui/checkbox';
import { FloatingWindow } from './ui/floating-window';
import { Input } from './ui/input';
import { Select } from './ui/select';
import { Tabs } from './ui/tabs';
import { Text } from './ui/text';
import { Textarea } from './ui/textarea';

const VERDICT_WORD: Record<PromptAuditVerdict, string> = {
  keep: 'Keep',
  rewrite: 'Rewrite',
  move: 'Move',
  question: 'Question',
};

const STATUS_INK: Record<PromptAuditStatus, string> = {
  new: 'text-warn',
  changed: 'text-err-ink',
  same: 'text-dialog-hint',
};

type Tab = 'prompt' | 'ledger' | 'auditor';
type Scope = { runtime?: string; audience?: string };

/** The label without the role that the gateway appends to a part that only one role gets. */
function partLabel(part: PromptAuditPart): string {
  return part.label.replace(/ \((leader|subagent)\)$/, '');
}

/**
 * The prompt audit as a popup over the session: every part of each system prompt with its
 * owner and tokens, the decisions about it, and the auditor that a person talks to before
 * sending the changes on. The gateway owns the state (routes 1 to 6); this file only paints
 * it and asks for the next step.
 */
export function PromptAudit({
  client,
  sid,
  onClose,
}: {
  client: GatewayClient;
  sid: string;
  onClose: () => void;
}) {
  return (
    <FloatingWindow title="Prompt audit" label={`Prompt audit of session ${sid}`} onClose={onClose}>
      <PromptAuditBody client={client} sid={sid} />
    </FloatingWindow>
  );
}

function PromptAuditBody({ client, sid }: { client: GatewayClient; sid: string }) {
  const [state, setState] = useState<PromptAuditState | null>(null);
  const [error, setError] = useState<string | null>(null);
  const [notice, setNotice] = useState<string | null>(null);
  const [tab, setTab] = useState<Tab>('prompt');
  const [scope, setScope] = useState<Scope>({});
  const [filter, setFilter] = useState<PromptAuditFilter>({ status: 'all', text: '' });
  const [openKey, setOpenKey] = useState<string | null>(null);
  const [notes, setNotes] = useState<Record<string, string>>({});
  const [closing, setClosing] = useState<Record<string, string>>({});
  const [chosen, setChosen] = useState<readonly string[]>([]);
  const [confirmsAccept, setConfirmsAccept] = useState(false);
  const [busy, setBusy] = useState(false);
  const [ask, setAsk] = useState<{ key: string; text: string } | null>(null);
  const [auditor, setAuditor] = useState<string | null>(null);

  const load = useCallback(() => readAudit(client, sid, setState, setError), [client, sid]);

  useEffect(() => {
    void load();
  }, [load]);

  // The auditor session is made once, when the pane first opens; the audit state then names
  // the same session, so a second visit makes nothing.
  const room = auditorRoom(auditor, state);
  useEffect(() => {
    if (tab !== 'auditor' || room) return;
    void askForAuditor(client, sid, setAuditor, setError);
  }, [tab, room, client, sid]);

  const variants = state?.variants ?? [];
  const runtimes = runtimesOf(variants);
  const audiences = audiencesOf(variants);
  const runtime = pickedOrFirst(scope.runtime, runtimes);
  const audience = pickedOrFirst(scope.audience, audiences);
  const variant = variants.length ? pickVariant(variants, runtime, audience) : undefined;
  const decisions = state?.decisions ?? [];
  const waiting = openDecisions(decisions);
  const ids = sendIds(decisions, new Set(chosen));
  const chosenSet = useMemo(() => new Set(chosen), [chosen]);
  const tally = variant ? statusTally(variant.parts) : { new: 0, changed: 0, same: 0 };
  const groups = groupParts(variant ? filterParts(variant.parts, filter) : []);

  /** One step against the gateway: the state is re-read after it, pass or fail. */
  const step = (action: () => Promise<unknown>, done: string) =>
    runAuditStep({ action, done, busy: setBusy, error: setError, notice: setNotice, reload: load });

  const decide = (part: PromptAuditPart, verdict: PromptAuditVerdict) => {
    if (!variant) return;
    const note = (notes[part.key] ?? '').trim();
    if (verdict !== 'keep' && !note) {
      setError('Say what should change before you send a verdict.');
      return;
    }
    setNotes((held) => ({ ...held, [part.key]: '' }));
    void step(
      () => client.promptAuditDecision(sid, { variant: variant.variant, key: part.key, verdict, ...(note ? { note } : {}) }),
      `${VERDICT_WORD[verdict]} recorded.`,
    );
  };

  const close = (decision: PromptAuditDecision) => {
    const note = (closing[decision.id] ?? '').trim();
    if (!note) {
      setError('Say what closed it: the commit, or why not.');
      return;
    }
    setClosing((held) => ({ ...held, [decision.id]: '' }));
    void step(() => client.promptAuditResolve(sid, decision.id, note), 'Decision closed.');
  };

  const accept = () => {
    setConfirmsAccept(false);
    void step(() => client.promptAuditAccept(sid), 'Baseline accepted.');
  };

  const send = () => {
    if (!ids.length) {
      setError('No change waits for the agent.');
      return;
    }
    setChosen([]);
    void step(() => client.promptAuditSend(sid, { ids }), sentNotice(ids.length));
  };

  return (
    <div className="flex min-h-0 flex-1 flex-col">
      <PromptSummary
        variant={variant}
        runtimes={runtimes}
        runtime={runtime}
        audiences={audiences}
        audience={audience}
        onRuntime={(value) => setScope((held) => ({ ...held, runtime: value }))}
        onAudience={(value) => setScope((held) => ({ ...held, audience: value }))}
      />
      <PromptNotice error={error} notice={notice} />
      <Tabs
        label="Prompt audit"
        className="flex min-h-0 flex-1 flex-col space-y-0"
        panelClassName="flex min-h-0 flex-1 flex-col"
        choices={[
          { id: 'prompt', label: 'Prompt' },
          { id: 'ledger', label: `Ledger (${waiting.length})` },
          { id: 'auditor', label: 'Auditor' },
        ]}
        selected={tab}
        onSelect={(id) => setTab(id as Tab)}
      >
        {tab === 'prompt' && (
          <PromptParts
            variant={variant}
            filter={filter}
            onFilter={setFilter}
            tally={tally}
            groups={groups}
            openKey={openKey}
            onOpenKey={setOpenKey}
            decisions={decisions}
            notes={notes}
            onNote={(key, value) => setNotes((held) => ({ ...held, [key]: value }))}
            busy={busy}
            onDecide={decide}
            onAsk={(part) => {
              setAsk({ key: part.key, text: part.content });
              setTab('auditor');
            }}
          />
        )}
        {tab === 'ledger' && (
          <PromptLedger
            decisions={decisions}
            waiting={waiting.length}
            chosen={chosenSet}
            closing={closing}
            busy={busy}
            onChoose={(id, checked) =>
              setChosen((held) => (checked ? [...held, id] : held.filter((row) => row !== id)))
            }
            onClosing={(id, value) => setClosing((held) => ({ ...held, [id]: value }))}
            onClose={close}
          />
        )}
        {tab === 'auditor' &&
          (room ? (
            <PromptAuditChat client={client} room={room} root={state?.root} ask={ask} />
          ) : (
            <Text variant="description" as="p" className="px-3 py-3">
              Opening the auditor...
            </Text>
          ))}
      </Tabs>
      <PromptFooter
        waiting={waiting.length}
        sending={ids.length}
        chosen={chosen.length}
        busy={busy}
        canAccept={!!variant}
        confirmsAccept={confirmsAccept}
        onAccept={accept}
        onCancelAccept={() => setConfirmsAccept(false)}
        onConfirmAccept={() => setConfirmsAccept(true)}
        onSend={send}
      />
    </div>
  );
}

/** Read the audit; an error replaces the notice under the summary. */
async function readAudit(
  client: GatewayClient,
  sid: string,
  setState: (state: PromptAuditState) => void,
  setError: (error: string | null) => void,
): Promise<void> {
  const answer = await attemptStep(async () => setState(await client.promptAudit(sid)));
  setError(answer ? `Could not read the audit: ${answer}` : null);
}

/** Ask for the auditor session of this audit (route 5). */
async function askForAuditor(
  client: GatewayClient,
  sid: string,
  setAuditor: (id: string) => void,
  setError: (error: string) => void,
): Promise<void> {
  const answer = await attemptStep(async () => setAuditor((await client.promptAuditAuditor(sid)).session_id));
  if (answer) setError(`Could not open the auditor: ${answer}`);
}

/** What the last step said: the error that it hit, or the note that it passed. */
function PromptNotice({ error, notice }: { error: string | null; notice: string | null }) {
  if (!error && !notice) return null;
  return (
    <p role="status" className={cn('shrink-0 px-3 py-1 font-mono text-meta', error ? 'text-err' : 'text-ok')}>
      {error ?? notice}
    </p>
  );
}

/** The totals of one variant, its runtime and role, and the bar of tokens by owner. */
function PromptSummary({
  variant,
  runtimes,
  runtime,
  audiences,
  audience,
  onRuntime,
  onAudience,
}: {
  variant?: PromptAuditVariant;
  runtimes: string[];
  runtime: string;
  audiences: string[];
  audience: string;
  onRuntime: (value: string) => void;
  onAudience: (value: string) => void;
}) {
  if (!variant) return null;
  return (
    <div className="shrink-0 border-b border-edge-strong px-3 py-2">
      <div className="flex flex-wrap items-center gap-x-2 gap-y-1">
        <Text variant="heading" as="span">
          {formatTokens(variant.tokens)}
        </Text>
        <Text variant="meta" as="span">
          tokens · {formatTokens(variant.chars)} characters · {variant.token_source} count ·{' '}
          {auditedLabel(variant)}
        </Text>
        <span className="min-w-2 flex-1" />
        <Select
          aria-label="Runtime"
          value={runtime}
          options={runtimes.map((name) => ({ value: name, label: name }))}
          onValueChange={onRuntime}
        />
        {audiences.length > 1 && (
          <Select
            aria-label="Role"
            value={audience}
            options={audiences.map((role) => ({ value: role, label: role }))}
            onValueChange={onAudience}
          />
        )}
      </div>
      {/* One band per part, as wide as its share of the tokens: the prompt as a whole. */}
      <div
        className="mt-2 flex h-2 gap-px"
        role="img"
        aria-label={`${variant.parts.length} parts of the prompt, by owner`}
      >
        {variant.parts.map((part) => (
          <span
            key={part.key}
            title={`${partLabel(part)} · ${part.owner} · ${formatTokens(part.tokens)} tokens`}
            className={cn('min-w-px', OWNER_TONE[ownerKind(part.owner)])}
            style={{ flexGrow: Math.max(part.tokens, 1) }}
          />
        ))}
      </div>
      <div className="mt-1.5 flex flex-wrap gap-x-4 gap-y-1">
        {variant.by_owner.map((owner) => (
          <span key={owner.owner} className="inline-flex items-center gap-1.5 font-mono text-meta text-dialog-hint">
            <span className={cn('size-2 shrink-0', OWNER_TONE[ownerKind(owner.owner)])} aria-hidden />
            {ownerName(owner.owner)}
            <b className="font-bold text-white">{formatTokens(owner.tokens)}</b>
          </span>
        ))}
      </div>
    </div>
  );
}

/** The status and text filters, and the parts they keep, grouped as the prompt reads. */
function PromptParts({
  variant,
  filter,
  onFilter,
  tally,
  groups,
  openKey,
  onOpenKey,
  decisions,
  notes,
  onNote,
  busy,
  onDecide,
  onAsk,
}: {
  variant?: PromptAuditVariant;
  filter: PromptAuditFilter;
  onFilter: (filter: PromptAuditFilter) => void;
  tally: Record<PromptAuditStatus, number>;
  groups: PromptAuditGroup[];
  openKey: string | null;
  onOpenKey: (key: string | null) => void;
  decisions: PromptAuditDecision[];
  notes: Record<string, string>;
  onNote: (key: string, value: string) => void;
  busy: boolean;
  onDecide: (part: PromptAuditPart, verdict: PromptAuditVerdict) => void;
  onAsk: (part: PromptAuditPart) => void;
}) {
  return (
    <div className="flex min-h-0 flex-1 flex-col">
      <div className="flex shrink-0 items-center gap-2 px-3 py-2">
        <Select
          aria-label="Part status"
          value={filter.status}
          options={[
            { value: 'all', label: `All (${variant?.parts.length ?? 0})` },
            { value: 'new', label: `New (${tally.new})` },
            { value: 'changed', label: `Changed (${tally.changed})` },
            { value: 'same', label: `Same (${tally.same})` },
          ]}
          onValueChange={(value) => onFilter({ ...filter, status: value as PromptAuditFilter['status'] })}
        />
        <Input
          aria-label="Filter parts"
          placeholder="Filter by label, owner or path"
          className="min-w-0 flex-1"
          value={filter.text}
          onChange={(event) => onFilter({ ...filter, text: event.target.value })}
        />
      </div>
      <div className="min-h-0 flex-1 overflow-y-auto" role="region" aria-label="Prompt parts">
        {groups.map((group) => (
          <section key={`${group.message}|${group.owner}|${group.parts[0].key}`}>
            <h3 className="flex items-center justify-between gap-3 border-y border-edge bg-panel-2 px-3 py-1 font-mono text-meta tracking-[0.06em] text-dialog-hint uppercase">
              <span className="min-w-0 truncate">
                {group.message} · {ownerName(group.owner)}
              </span>
              <span className="tabular-nums">{formatTokens(group.tokens)}</span>
            </h3>
            {group.parts.map((part) => (
              <div key={part.key} className="border-b border-edge">
                <button
                  type="button"
                  aria-expanded={openKey === part.key}
                  className="flex min-h-12 w-full items-center gap-3 px-3 py-1.5 text-left hover:bg-hover focus-visible:ring-1 focus-visible:ring-inset focus-visible:ring-accent focus-visible:outline-none"
                  onClick={() => onOpenKey(openKey === part.key ? null : part.key)}
                >
                  <span className="min-w-0 flex-1">
                    <span className="block truncate font-mono text-ui text-white">{partLabel(part)}</span>
                    <span className="flex items-center gap-2 font-mono text-meta text-dialog-hint">
                      <span className={cn('size-2 shrink-0', OWNER_TONE[ownerKind(part.owner)])} aria-hidden />
                      <span className="truncate">{part.owner}</span>
                      {part.status !== 'same' && <span className={STATUS_INK[part.status]}>{part.status}</span>}
                      {decisionsAbout(decisions, part.key, variant?.variant ?? '').length > 0 && (
                        <span className="text-warn">asked</span>
                      )}
                    </span>
                  </span>
                  <span className="shrink-0 font-mono text-ui text-dialog-hint tabular-nums">
                    {formatTokens(part.tokens)}
                  </span>
                </button>
                {openKey === part.key && (
                  <PromptPartDetail
                    part={part}
                    note={notes[part.key] ?? ''}
                    onNote={(value) => onNote(part.key, value)}
                    busy={busy}
                    decisions={decisionsAbout(decisions, part.key, variant?.variant ?? '')}
                    onDecide={onDecide}
                    onAsk={onAsk}
                  />
                )}
              </div>
            ))}
          </section>
        ))}
        {!groups.length && (
          <Text variant="description" as="p" className="px-3 py-3">
            {variant ? 'No part matches this filter.' : 'The gateway sent no prompt for this session.'}
          </Text>
        )}
      </div>
    </div>
  );
}

/** One part: its text, where it lives, and the verdict that a person sends about it. */
function PromptPartDetail({
  part,
  note,
  onNote,
  busy,
  decisions,
  onDecide,
  onAsk,
}: {
  part: PromptAuditPart;
  note: string;
  onNote: (value: string) => void;
  busy: boolean;
  decisions: PromptAuditDecision[];
  onDecide: (part: PromptAuditPart, verdict: PromptAuditVerdict) => void;
  onAsk: (part: PromptAuditPart) => void;
}) {
  return (
    <div className="border-t border-edge bg-box px-3 py-2">
      <div className="flex flex-wrap items-center gap-x-3 gap-y-1 font-mono text-meta text-dialog-hint">
        <span className="tabular-nums">{formatTokens(part.tokens)} tokens</span>
        <span className="tabular-nums">{formatTokens(part.chars)} characters</span>
        {part.path && (
          <span className="min-w-0 truncate" title={part.path}>
            {part.path}
          </span>
        )}
        <span className="min-w-0 truncate">{part.key}</span>
      </div>
      <pre className="mt-2 max-h-64 overflow-auto border border-edge bg-code p-2 font-mono text-meta whitespace-pre-wrap break-words text-code-foreground">
        {part.content}
      </pre>
      <div className="mt-2 flex flex-col gap-2 sm:flex-row sm:items-end">
        <Textarea
          aria-label={`Note about ${partLabel(part)}`}
          placeholder="What should change?"
          rows={2}
          className="min-h-9 min-w-0 flex-1 py-1.5"
          value={note}
          onChange={(event) => onNote(event.target.value)}
        />
        <div className="flex flex-wrap gap-1.5">
          {PROMPT_AUDIT_VERDICTS.map((verdict) => (
            <Button
              key={verdict}
              size="sm"
              variant={verdict === 'keep' ? 'outline' : 'default'}
              aria-label={`${VERDICT_WORD[verdict]} ${partLabel(part)}`}
              disabled={busy}
              onClick={() => onDecide(part, verdict)}
            >
              {VERDICT_WORD[verdict]}
            </Button>
          ))}
        </div>
      </div>
      <div className="mt-2 flex flex-wrap items-center gap-2">
        <Button variant="meta" onClick={() => onAsk(part)}>
          Ask the auditor
        </Button>
        {decisions.map((decision) => (
          <Text key={decision.id} variant="meta" as="span">
            {VERDICT_WORD[decision.verdict]}: {decision.note || 'no note'}
            {decision.stale ? ' · text changed since' : ''}
          </Text>
        ))}
      </div>
    </div>
  );
}

/** The ledger: every decision, the ones that still wait first, and the note that closes one. */
function PromptLedger({
  decisions,
  waiting,
  chosen,
  closing,
  busy,
  onChoose,
  onClosing,
  onClose,
}: {
  decisions: PromptAuditDecision[];
  waiting: number;
  chosen: ReadonlySet<string>;
  closing: Record<string, string>;
  busy: boolean;
  onChoose: (id: string, checked: boolean) => void;
  onClosing: (id: string, value: string) => void;
  onClose: (decision: PromptAuditDecision) => void;
}) {
  return (
    <div className="min-h-0 flex-1 overflow-y-auto" role="region" aria-label="Decisions">
      <p className="px-3 py-2 font-mono text-meta text-dialog-hint">
        {waiting === 0
          ? 'No change waits for the agent.'
          : `${waiting} open · ${decisions.length - waiting} closed`}
      </p>
      {decisions.map((decision) => (
        <div key={decision.id} className="flex items-start gap-2 border-b border-edge px-3 py-2">
          <Checkbox
            // A row checkbox fills the flex row that it sits in; here it shares the row with
            // the decision, so it keeps its own width and the text keeps the rest.
            variant="icon"
            className="w-8 shrink-0 self-start"
            aria-label={`Send the decision about ${decision.key}`}
            checked={chosen.has(decision.id)}
            disabled={decision.resolved !== null || busy}
            onCheckedChange={(checked) => onChoose(decision.id, checked)}
          />
          <div className="min-w-0 flex-1">
            <div className="flex flex-wrap items-center gap-x-2 gap-y-0.5 font-mono text-meta text-dialog-hint">
              <span className="font-bold text-warn">{VERDICT_WORD[decision.verdict]}</span>
              <span className="min-w-0 truncate text-white">{decision.key}</span>
              <span>{decision.variant}</span>
              <span>{decision.by}</span>
              <span className="tabular-nums">{day(decision.at)}</span>
              {decision.stale && <span className="text-err-ink">text changed since</span>}
              {decision.resolved && <span className="text-ok">closed: {decision.resolved}</span>}
            </div>
            {decision.note && (
              <p className="mt-0.5 font-mono text-ui whitespace-pre-wrap text-white">{decision.note}</p>
            )}
            {/* A touch face gives a small button a taller hit area, so the note field and
                the Close mark stand in a column there; a mouse has no such area and they
                share a row. */}
            {decision.resolved === null && (
              <div className="mt-1 flex flex-col gap-2 mouse:flex-row mouse:items-center mouse:gap-2">
                <Input
                  aria-label={`Close the decision about ${decision.key}`}
                  placeholder="Done in <sha>, or why not"
                  className="min-w-0 flex-1"
                  value={closing[decision.id] ?? ''}
                  onChange={(event) => onClosing(decision.id, event.target.value)}
                />
                <Button
                  size="sm"
                  variant="outline"
                  className="self-start after:content-none mouse:self-auto"
                  disabled={busy}
                  onClick={() => onClose(decision)}
                >
                  Close
                </Button>
              </div>
            )}
          </div>
        </div>
      ))}
      {!decisions.length && (
        <Text variant="description" as="p" className="px-3 pb-3">
          Nobody decided about a part yet.
        </Text>
      )}
    </div>
  );
}

/** The whole audit in two verbs: write the baseline a person read, or send the changes on. */
function PromptFooter({
  waiting,
  sending,
  chosen,
  busy,
  canAccept,
  confirmsAccept,
  onAccept,
  onCancelAccept,
  onConfirmAccept,
  onSend,
}: {
  waiting: number;
  sending: number;
  chosen: number;
  busy: boolean;
  canAccept: boolean;
  confirmsAccept: boolean;
  onAccept: () => void;
  onCancelAccept: () => void;
  onConfirmAccept: () => void;
  onSend: () => void;
}) {
  return (
    <div className="flex shrink-0 flex-wrap items-center gap-2 border-t border-edge-strong bg-panel-2 px-3 py-2">
      <Text variant="meta" as="span">
        {waiting} open · {chosen ? `${chosen} chosen` : 'all open'}
      </Text>
      <span className="min-w-2 flex-1" />
      {confirmsAccept ? (
        <>
          <Text variant="meta" as="span">
            Write the prompt as audited?
          </Text>
          <Button size="sm" variant="default" disabled={busy} onClick={onAccept}>
            Accept
          </Button>
          <Button size="sm" variant="outline" onClick={onCancelAccept}>
            Cancel
          </Button>
        </>
      ) : (
        <Button size="sm" variant="outline" disabled={busy || !canAccept} onClick={onConfirmAccept}>
          Accept baseline
        </Button>
      )}
      <Button size="sm" variant="default" disabled={busy || !waiting} onClick={onSend}>
        Send to session ({sending})
      </Button>
    </div>
  );
}
