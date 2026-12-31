import { useId, useState } from 'react';
import { humanizeCount } from '@/lib/usage';
import type { RequestHealth } from '@/lib/wire.generated';
import { CollapsibleTrigger, CollapsibleContent } from '@/components/Collapsible/Collapsible';
import { Text } from '@/components/Text/Text';

/** Signed change between two measured inputs: `-23.5k` shortened, `+1.2k` grown. */
function netChange(before: number, after: number): string {
  if (after === before) return '0';
  const sign = after > before ? '+' : '-';
  return `${sign}${humanizeCount(Math.abs(before - after))}`;
}

/** Context pressure, prompt provenance and filesystem access in session metrics. */
export function SessionHealth({ snapshot }: { snapshot?: RequestHealth }) {
  if (!snapshot)
    return (
      <section aria-label="Session health" className="mb-(--layout-lg)">
        <Text as="h3" variant="section">Session health</Text>
        <Text as="p" variant="description" className="mt-(--layout-xs)">Context measurement unavailable</Text>
      </section>
    );

  const {
    last_request_tokens: input,
    budget_tokens: budget,
    reminder_tokens: reminder,
    budget_used_percent: percent,
    budget_used_ratio: ratio,
    budget_remaining_tokens: remaining,
    budget_overage_tokens: overage,
  } = snapshot;
  const stale = snapshot.stale === true;
  const projected = snapshot.projected_input_tokens;
  const beforeFold = snapshot.before_fold_input_tokens;
  const hasBudget = percent !== undefined && budget !== undefined && ratio !== undefined;
  const atLimit = snapshot.budget_state === 'input-limit';
  const overBudget = snapshot.budget_state === 'over-budget' || atLimit;
  const reminded = snapshot.budget_state === 'fold-reminder';
  const state =
    {
      'budget-unreported': 'Budget not reported',
      'within-budget': 'Within budget',
      'fold-reminder': 'Fold reminder',
      'over-budget': 'Over budget',
      'input-limit': 'Input limit reached',
    }[snapshot.budget_state] ?? 'Budget not reported';
  const ink = overBudget ? 'text-err' : reminded ? 'text-warn' : 'text-white';

  return (
    <section aria-label="Session health" className="face-app">
      <div className="flex flex-wrap items-baseline justify-between gap-x-(--layout-md) gap-y-(--layout-xs)">
        <Text as="h3" variant="section">Session health</Text>
        <span className={`type-session-detail emphasis-strong ${ink}`}>{state}</span>
      </div>
      {stale && (
        <Text as="p" variant="meta" className="mt-(--layout-xs)">
          Earlier measurement · #{snapshot.call} · awaiting the next measurement
        </Text>
      )}
      <div className="mt-(--layout-lg) flex flex-wrap items-end justify-between gap-(--layout-gap)">
        <div>
          <Text as="p" variant="meta">Context / working budget</Text>
          <p
            className="mt-(--layout-xs) type-head emphasis-strong figures-table text-white"
            title={`${input.toLocaleString('en-US')} / ${budget?.toLocaleString('en-US') ?? 'unreported budget'} tokens`}
          >
            {humanizeCount(input)}{' '}
            <span className="emphasis-regular text-dialog-hint">
              / {hasBudget ? humanizeCount(budget) : 'Not reported'}
            </span>
          </p>
        </div>
        {percent !== undefined && (
          <p className={`type-head emphasis-strong figures-table ${ink}`}>{percent}%</p>
        )}
      </div>
      {hasBudget && (
        <meter
          aria-label="Context budget"
          aria-valuetext={`${input.toLocaleString('en-US')} of ${budget.toLocaleString('en-US')} tokens; ${percent}% of working budget`}
          min={0}
          max={1}
          value={ratio}
          optimum={0}
          className={`mt-(--layout-sm) block h-2 w-full appearance-none bg-edge [&::-webkit-meter-bar]:h-2 [&::-webkit-meter-bar]:rounded-none [&::-webkit-meter-bar]:border-0 [&::-webkit-meter-bar]:bg-none [&::-webkit-meter-bar]:bg-edge [&::-webkit-meter-optimum-value]:bg-none [&::-webkit-meter-suboptimum-value]:bg-none [&::-webkit-meter-even-less-good-value]:bg-none ${overBudget ? '[&::-webkit-meter-optimum-value]:bg-err [&::-webkit-meter-suboptimum-value]:bg-err [&::-webkit-meter-even-less-good-value]:bg-err [&::-moz-meter-bar]:bg-err' : reminded ? '[&::-webkit-meter-optimum-value]:bg-warn [&::-webkit-meter-suboptimum-value]:bg-warn [&::-webkit-meter-even-less-good-value]:bg-warn [&::-moz-meter-bar]:bg-warn' : '[&::-webkit-meter-optimum-value]:bg-accent [&::-webkit-meter-suboptimum-value]:bg-accent [&::-webkit-meter-even-less-good-value]:bg-accent [&::-moz-meter-bar]:bg-accent'}`}
        />
      )}
      <BudgetProjection {...{ projected, beforeFold, stale, input, reminder, remaining, overage, snapshot }} />
    </section>
  );
}

function HealthDetails({ snapshot }: { snapshot: RequestHealth }) {
  const [partsOpen, setPartsOpen] = useState(false);
  const [rootsOpen, setRootsOpen] = useState(false);
  const id = useId();
  const { breakdown, roots, last_request_tokens: input } = snapshot;
  const isPrepared = snapshot.counted_projection === 'prepared-request';
  return (
    <div className="mt-(--layout-lg) border-t border-edge-strong py-(--layout-compact)">
      {breakdown?.length ? (
        <>
          <CollapsibleTrigger className="emphasis-strong text-white"
            open={partsOpen}
            aria-controls={`${id}-parts`}
            onClick={() => setPartsOpen(!partsOpen)}
          >
            <span className="min-w-0 py-(--layout-control)">
              <span className="block">Context breakdown</span>
              <span className="block type-session-detail emphasis-regular text-dialog-hint">
                {isPrepared ? 'Prepared request' : 'Logical request'} · split of reported input
              </span>
            </span>
          </CollapsibleTrigger>
          <CollapsibleContent open={partsOpen} id={`${id}-parts`} className="pb-(--layout-md) pl-(--layout-control-wide)">
            <dl className="mb-(--layout-lg) space-y-(--layout-sm) type-session-detail">
              <div className="flex flex-wrap items-baseline justify-between gap-x-(--layout-md) gap-y-(--layout-xs)">
                <dt className="text-dialog-hint">Provider-reported input</dt>
                <dd className="figures-table text-white">
                  {input.toLocaleString('en-US')} tokens
                </dd>
              </div>
            </dl>
            <dl className="space-y-(--layout-md) type-session-detail">
              {breakdown.map((part) => (
                <div
                  key={`${part.label}:${part.path ?? ''}`}
                  className="grid grid-cols-[minmax(0,1fr)_auto] items-baseline gap-x-(--layout-md)"
                >
                  <dt className="text-white">{part.label}</dt>
                  <dd className="figures-table text-white">≈{humanizeCount(part.tokens)}</dd>
                  {part.path && (
                    <dd className="col-span-2 mt-(--layout-hairline) break-all text-dialog-hint">
                      {part.path}
                    </dd>
                  )}
                </div>
              ))}
            </dl>
            <Text as="p" variant="description" className="mt-(--layout-md)">
              {isPrepared
                ? 'Splits the reported input of the prepared request.'
                : 'Splits the reported input over messages and tools.'}
            </Text>
          </CollapsibleContent>
        </>
      ) : (
        <p className="py-(--layout-md) type-session-detail text-dialog-hint">Prompt breakdown unavailable</p>
      )}

      {roots ? (
        <>
          <CollapsibleTrigger className="emphasis-strong text-white"
            open={rootsOpen}
            aria-controls={`${id}-roots`}
            onClick={() => setRootsOpen(!rootsOpen)}
          >
            <span className="min-w-0 py-(--layout-control)">
              <span className="block">Linked filesystems</span>
              <span className="block type-session-detail emphasis-regular text-dialog-hint">
                {snapshot.root_count ?? '—'} available · {snapshot.estimated_root_count ?? '—'}{' '}
                with guidance estimates
              </span>
            </span>
          </CollapsibleTrigger>
          <CollapsibleContent open={rootsOpen} id={`${id}-roots`} className="pb-(--layout-md) pl-(--layout-control-wide)">
            <ul className="space-y-(--layout-md) type-session-detail">
              {roots.map((item) => (
                <li key={item.path}>
                  <p className="break-all text-white">{item.path}</p>
                  <p className="mt-(--layout-hairline) text-dialog-hint">
                    {item.guidance?.status === 'available'
                      ? `${item.guidance.path.split('/').pop()} · ≈${humanizeCount(item.guidance.tokens)} tokens on disk`
                      : item.guidance?.status === 'missing'
                        ? 'No AGENTS.md or CLAUDE.md'
                        : item.guidance?.status === 'error'
                          ? 'Could not read guidance · check file access'
                          : 'Guidance estimate unavailable'}
                  </p>
                </li>
              ))}
            </ul>
            <Text as="p" variant="description" className="mt-(--layout-md)">
              Sizes on disk, not context usage.
            </Text>
          </CollapsibleContent>
        </>
      ) : (
        <p className="py-(--layout-md) type-session-detail text-dialog-hint">Linked filesystem details unavailable</p>
      )}
    </div>
  );
}

function BudgetProjection({ projected, beforeFold, stale, input, reminder, remaining, overage, snapshot }: {
  projected: number | undefined;
  beforeFold: number | undefined;
  stale: boolean;
  input: number;
  reminder: number | undefined;
  remaining: number | undefined;
  overage: number | undefined;
  snapshot: RequestHealth;
}) {
  return (
    <>
      {projected !== undefined && projected > 0 && (
        <div className="mt-(--layout-sm) flex flex-wrap items-baseline justify-between gap-x-(--layout-md) type-session-detail">
          <span className="text-dialog-hint">Projected after fold</span>
          <span className="figures-table text-white">≈{humanizeCount(projected)}</span>
        </div>
      )}
      {beforeFold !== undefined && beforeFold > 0 && !stale && (
        <div className="mt-(--layout-xs) flex flex-wrap items-baseline justify-between gap-x-(--layout-md) type-session-detail">
          <span className="text-dialog-hint">Fold change</span>
          <span className="figures-table text-white">
            {humanizeCount(beforeFold)} → {humanizeCount(input)}{' '}
            <span className="text-dialog-hint">· net {netChange(beforeFold, input)}</span>
          </span>
        </div>
      )}
      <div className="mt-(--layout-sm) flex flex-wrap justify-between gap-x-(--layout-md) gap-y-(--layout-xs) type-session-detail text-dialog-hint">
        <span>
          {reminder === undefined
            ? 'Reminder not reported'
            : `Reminder at ${humanizeCount(reminder)}`}
        </span>
        <span>
          {remaining !== undefined
            ? `${humanizeCount(remaining)} budget left`
            : overage !== undefined
              ? `${humanizeCount(overage)} over budget`
              : 'Working budget was not recorded'}
        </span>
      </div>
      {snapshot.model_input_limit !== undefined && (
        <Text as="p" variant="meta" className="mt-(--layout-sm)">
          Input limit {humanizeCount(snapshot.model_input_limit)} · percentages use the working
          budget
        </Text>
      )}

      <HealthDetails snapshot={snapshot} />
    </>
  );
}
