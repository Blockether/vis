import { SearchInput } from '@/components/SearchInput/SearchInput';
import { useCallback, useEffect, useLayoutEffect, useMemo, useRef, useState } from 'react';

import type { GatewayClient } from '@/lib/gateway';
import {
  attemptStep,
  auditedLabel,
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
  type PromptAuditFilter,
  type PromptAuditGroup,
} from '@/lib/prompt-audit';
import { cn } from '@/lib/utils';
import type {
  PromptAudit as WirePromptAudit,
  PromptAuditDecision,
  PromptAuditPart,
  PromptAuditVariant,
  PromptAuditVerdict,
} from '@/lib/wire.generated';
import { Button } from '@/components/Button/Button';
import { Checkbox } from '@/components/Checkbox/Checkbox';
import { FloatingWindow } from '@/components/FloatingWindow/FloatingWindow';
import { Input } from '@/components/Input/Input';
import { Select } from '@/components/Select/Select';
import { Tabs } from '@/components/Tabs/Tabs';
import { Text } from '@/components/Text/Text';
import { Textarea } from '@/components/Textarea/Textarea';

const VERDICT_WORD: Record<PromptAuditVerdict, string> = {
  keep: 'Keep',
  rewrite: 'Rewrite',
  move: 'Move',
  question: 'Question',
};

const STATUS_INK: Record<PromptAuditPart['status'], string> = {
  new: 'text-warn',
  changed: 'text-err-ink',
  same: 'text-dialog-hint',
};

type Tab = 'prompt' | 'ledger';
type Scope = { runtime?: string; audience?: string };

/** The label without the role that the gateway appends to a part that only one role gets. */
function partLabel(part: PromptAuditPart): string {
  return part.label.replace(/ \((leader|subagent)\)$/, '');
}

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
  const [state, setState] = useState<WirePromptAudit | null>(null);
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

  const load = useCallback(() => readAudit(client, sid, setState, setError), [client, sid]);

  useEffect(() => {
    void load();
  }, [load]);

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
  setState: (state: WirePromptAudit) => void,
  setError: (error: string | null) => void,
): Promise<void> {
  const answer = await attemptStep(async () => setState(await client.promptAudit(sid)));
  setError(answer ? `Could not read the audit: ${answer}` : null);
}

/** What the last step said: the error that it hit, or the note that it passed. */
function PromptNotice({ error, notice }: { error: string | null; notice: string | null }) {
  if (!error && !notice) return null;
  return (
    <p role="status" className={cn('shrink-0 px-(--layout-gutter) py-(--layout-xs) face-app type-caption', error ? 'text-err' : 'text-ok')}>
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
    <div className="shrink-0 border-b border-edge-strong px-(--layout-gutter) py-(--layout-sm)">
      <div className="flex flex-wrap items-center gap-x-(--layout-gap) gap-y-(--layout-xs)">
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
        className="mt-(--layout-sm) flex h-2 gap-(--layout-pixel)"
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
      <div className="mt-(--layout-compact) flex flex-wrap gap-x-(--layout-lg) gap-y-(--layout-xs)">
        {variant.by_owner.map((owner) => (
          <span key={owner.owner} className="inline-flex items-center gap-(--layout-compact) face-app type-caption text-dialog-hint">
            <span className={cn('size-2 shrink-0', OWNER_TONE[ownerKind(owner.owner)])} aria-hidden />
            {ownerName(owner.owner)}
            <b className="emphasis-strong text-white">{formatTokens(owner.tokens)}</b>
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
}: {
  variant?: PromptAuditVariant;
  filter: PromptAuditFilter;
  onFilter: (filter: PromptAuditFilter) => void;
  tally: Record<PromptAuditPart['status'], number>;
  groups: PromptAuditGroup[];
  openKey: string | null;
  onOpenKey: (key: string | null) => void;
  decisions: PromptAuditDecision[];
  notes: Record<string, string>;
  onNote: (key: string, value: string) => void;
  busy: boolean;
  onDecide: (part: PromptAuditPart, verdict: PromptAuditVerdict) => void;
}) {
  const list = useRef<HTMLDivElement>(null);
  const expanded = useRef<HTMLDivElement>(null);
  useLayoutEffect(() => {
    if (!list.current || !expanded.current) return;
    const view = list.current.getBoundingClientRect();
    const row = expanded.current.getBoundingClientRect();
    if (row.top < view.top || row.bottom > view.bottom) {
      list.current.scrollTop += row.top - view.top;
    }
  }, [openKey]);

  return (
    <div className="flex min-h-0 flex-1 flex-col">
      <div className="flex shrink-0 items-center py-(--layout-sm)">
        <div className="pl-(--layout-gutter)">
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
        </div>
        <SearchInput
          type="text"
          onClear={() => onFilter({ ...filter, text: '' })}
          aria-label="Filter parts"
          placeholder="Filter by label, owner or path"
          className="min-w-0 flex-1"
          value={filter.text}
          onChange={(event) => onFilter({ ...filter, text: event.target.value })}
        />
      </div>
      <div ref={list} className="min-h-0 flex-1 overflow-y-auto" role="region" aria-label="Prompt parts">
        {groups.map((group) => (
          <section key={`${group.message}|${group.owner}|${group.parts[0].key}`}>
            <h3 className="flex items-center justify-between gap-(--layout-md) border-y border-edge bg-panel-2 px-(--layout-gutter) py-(--layout-xs) face-app type-caption spacing-band text-dialog-hint casing-heading">
              <span className="min-w-0 truncate">
                {group.message} · {ownerName(group.owner)}
              </span>
              <span className="figures-table">{formatTokens(group.tokens)}</span>
            </h3>
            {group.parts.map((part) => (
              <div
                key={part.key}
                ref={openKey === part.key ? expanded : undefined}
                className="border-b border-edge"
              >
                <Button variant="plain" nativeClick
                  type="button"
                  aria-expanded={openKey === part.key}
                  className="flex min-h-12 w-full items-center gap-(--layout-md) px-(--layout-gutter) py-(--layout-compact) text-left hover:bg-hover focus-visible:ring-(length:--focus-thin-width) focus-visible:ring-inset focus-visible:ring-accent-edge focus-visible:outline-none"
                  onClick={() => onOpenKey(openKey === part.key ? null : part.key)}
                >
                  <span className="min-w-0 flex-1">
                    <span className="block truncate face-app type-detail text-white">{partLabel(part)}</span>
                    <span className="flex items-center gap-(--layout-gap) face-app type-caption text-dialog-hint">
                      <span className={cn('size-2 shrink-0', OWNER_TONE[ownerKind(part.owner)])} aria-hidden />
                      <span className="truncate">{part.owner}</span>
                      {part.status !== 'same' && <span className={STATUS_INK[part.status]}>{part.status}</span>}
                      {decisionsAbout(decisions, part.key, variant?.variant ?? '').length > 0 && (
                        <span className="text-warn">asked</span>
                      )}
                    </span>
                  </span>
                  <span className="shrink-0 face-app type-detail text-dialog-hint figures-table">
                    {formatTokens(part.tokens)}
                  </span>
                </Button>
                {openKey === part.key && (
                  <PromptPartDetail
                    part={part}
                    note={notes[part.key] ?? ''}
                    onNote={(value) => onNote(part.key, value)}
                    busy={busy}
                    decisions={decisionsAbout(decisions, part.key, variant?.variant ?? '')}
                    onDecide={onDecide}
                  />
                )}
              </div>
            ))}
          </section>
        ))}
        {!groups.length && (
          <Text variant="description" as="p" className="px-(--layout-gutter) py-(--layout-md)">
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
}: {
  part: PromptAuditPart;
  note: string;
  onNote: (value: string) => void;
  busy: boolean;
  decisions: PromptAuditDecision[];
  onDecide: (part: PromptAuditPart, verdict: PromptAuditVerdict) => void;
}) {
  return (
    <div className="border-t border-edge bg-box px-(--layout-gutter) py-(--layout-sm)">
      <div className="flex flex-wrap items-center gap-x-(--layout-md) gap-y-(--layout-xs) face-app type-caption text-dialog-hint">
        <span className="figures-table">{formatTokens(part.tokens)} tokens</span>
        <span className="figures-table">{formatTokens(part.chars)} characters</span>
        {part.path && (
          <span className="min-w-0 truncate" title={part.path}>
            {part.path}
          </span>
        )}
        <span className="min-w-0 truncate">{part.key}</span>
      </div>
      <pre className="mt-(--layout-sm) max-h-64 overflow-auto border border-edge bg-code p-(--layout-sm) face-app type-caption whitespace-pre-wrap break-words text-code-foreground">
        {part.content}
      </pre>
      <div className="mt-(--layout-sm) flex flex-col gap-(--layout-gap) sm:flex-row sm:items-end">
        <Textarea
          aria-label={`Note about ${partLabel(part)}`}
          placeholder="What should change?"
          rows={2}
          className="min-h-9 min-w-0 flex-1 py-(--layout-compact)"
          value={note}
          onChange={(event) => onNote(event.target.value)}
        />
        <div className="flex flex-wrap gap-(--layout-compact)">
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
      {decisions.length > 0 && (
        <div className="mt-(--layout-sm) flex flex-wrap items-center gap-(--layout-gap)">
          {decisions.map((decision) => (
            <Text key={decision.id} variant="meta" as="span">
              {VERDICT_WORD[decision.verdict]}: {decision.note || 'no note'}
              {decision.stale ? ' · text changed since' : ''}
            </Text>
          ))}
        </div>
      )}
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
      <p className="px-(--layout-gutter) py-(--layout-sm) face-app type-caption text-dialog-hint">
        {waiting === 0
          ? 'No change waits for the agent.'
          : `${waiting} open · ${decisions.length - waiting} closed`}
      </p>
      {decisions.map((decision) => (
        <div key={decision.id} className="flex items-start gap-(--layout-gap) border-b border-edge px-(--layout-gutter) py-(--layout-sm)">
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
            <div className="flex flex-wrap items-center gap-x-(--layout-gap) gap-y-(--layout-hairline) face-app type-caption text-dialog-hint">
              <span className="emphasis-strong text-warn">{VERDICT_WORD[decision.verdict]}</span>
              <span className="min-w-0 truncate text-white">{decision.key}</span>
              <span>{decision.variant}</span>
              <span>{decision.by}</span>
              <span className="figures-table">{day(decision.at)}</span>
              {decision.stale && <span className="text-err-ink">text changed since</span>}
              {decision.resolved && <span className="text-ok">closed: {decision.resolved}</span>}
            </div>
            {decision.note && (
              <p className="mt-(--layout-hairline) face-app type-detail whitespace-pre-wrap text-white">{decision.note}</p>
            )}
            {/* A touch face gives a small button a taller hit area, so the note field and
                the Close mark stand in a column there; a mouse has no such area and they
                share a row. */}
            {decision.resolved === null && (
              <div className="mt-(--layout-xs) flex flex-col gap-(--layout-gap) mouse:flex-row mouse:items-center mouse:gap-(--layout-gap)">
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
        <Text variant="description" as="p" className="px-(--layout-gutter) pb-(--layout-md)">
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
    <div className="flex shrink-0 flex-wrap items-center gap-(--layout-gap) border-t border-edge-strong bg-panel-2 px-(--layout-gutter) py-(--layout-sm)">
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
          <Button size="sm" variant="cancel" onClick={onCancelAccept}>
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
