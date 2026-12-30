import { LIST_EDGE } from '@/components/Text/Text';
import { SessionHealth } from '@/components/SessionHealth/SessionHealth';
import { LIST_EDGE_END } from '@/lib/ui/navigator-style';
import type { Session, SessionUsageTotals } from '@/lib/wire.generated';

export function SessionStatsPanel({
  session,
  usage,
  phase,
  wide = false,
}: {
  session: Pick<Session, 'model' | 'model_pref'>;
  usage: SessionUsageTotals | null;
  phase: 'loading' | 'ready' | 'error';
  /** Fill the column it stands in, as the transcript export does, not the list's 2xl width. */
  wide?: boolean;
}) {
  return (
    <div
      className={`${wide ? 'w-full' : 'max-w-2xl'} border-t border-edge-strong bg-panel-2 py-(--layout-lg) face-app ${LIST_EDGE} ${LIST_EDGE_END}`}
    >
      {phase === 'loading' && (
        <p role="status" className="type-navigation-detail text-dialog-hint">
          Reading session metrics…
        </p>
      )}
      {phase === 'error' && (
        <p role="alert" className="type-navigation-detail text-warn">
          Session metrics unavailable. Close and reopen details to retry.
        </p>
      )}
      {phase === 'ready' && !usage && (
        <p className="type-navigation-detail text-dialog-hint">
          No measured calls yet. Metrics appear after the first model response.
        </p>
      )}
      {phase === 'ready' && usage && (
        <>
          <SessionHealth snapshot={usage.health} />
          <h3 className="border-t border-edge-strong pt-(--layout-lg) type-navigation-title emphasis-strong text-white">
            Session totals
          </h3>
          <dl className="mt-(--layout-md) grid grid-cols-4 gap-x-(--layout-md) gap-y-(--layout-md)">
            <Stat label="Input" value={compactCount(usage.input_tokens)} />
            <Stat label="Output" value={compactCount(usage.output_tokens)} />
            <Stat
              label={usage.subagents || usage.extensions ? 'Session cost' : 'Cost'}
              value={formatUsd(usage.cost_usd)}
            />
            <Stat label="Folds" value={compactCount(usage.fold_count)} />
            <Stat label="Turns" value={compactCount(usage.turn_count)} />
            <Stat label="Calls" value={compactCount(usage.iteration_count)} />
            <Stat label="Tools" value={compactCount(usage.tool_call_count)} />
            <Stat label="Failures" value={compactCount(usage.tool_failure_count)} />
          </dl>
          <UsageSources {...{ usage }} />
          <PromptCache usage={usage} />
          <dl className="mt-(--layout-control) flex flex-wrap items-baseline gap-x-(--layout-md) gap-y-(--layout-xs) border-t border-edge pt-(--layout-sm)">
            {/* `/usage` names the model the session actually RAN on, but only
                once a turn has finished stamping it — a live session's newest
                turn has none. The pin (list row) and the state's root model are
                the standing answers, so fall back to those instead of a dash. */}
            <Meta
              label="Model"
              value={usage.model || session.model_pref?.model || session.model || '—'}
              title={usage.provider || session.model_pref?.provider}
            />
            <Meta
              label="Active"
              value={formatDuration(usage.duration_ms)}
              title="Time spent inside turns"
            />
          </dl>
        </>
      )}
    </div>
  );
}

function PromptCache({ usage }: { usage: SessionUsageTotals }) {
  const cacheReadShare = usage.cache_read_share_percent;
  const reuseCoverage = usage.reusable_prefix_coverage_percent;
  // The coverage number is only as good as the calls it was measured on, so the
  // card prints its sample beside it: a bold percentage over an undisclosed
  // denominator is the trick this pair exists to refuse.
  const reuseSamples = usage.prompt_cache_sample_count;
  const reuseIsEstimated = usage.reusable_prefix_estimated;

  return (
    <dl
      aria-label="Prompt cache"
      className="mt-(--layout-control) grid grid-cols-2 gap-(--layout-md) border-t border-edge pt-(--layout-sm)"
    >
      <CacheStat
        label="Cached input"
        value={typeof cacheReadShare === 'number' ? `${cacheReadShare}%` : '—'}
        explanation="Input read from cache"
      />
      <CacheStat
        label="Reuse coverage"
        value={
          typeof reuseCoverage === 'number'
            ? `${reuseIsEstimated ? '≈' : ''}${reuseCoverage}%`
            : '—'
        }
        explanation={
          typeof reuseSamples === 'number'
            ? `${reuseIsEstimated ? 'Estimated reuse' : 'Reused'} prior input · ${compactCount(reuseSamples)} of ${compactCount(usage.iteration_count)} calls`
            : `${reuseIsEstimated ? 'Estimated reuse' : 'Reused'} prior input`
        }
      />
    </dl>
  );
}

function Stat({ label, value }: { label: string; value: string }) {
  return (
    <div className="min-w-0">
      <dt className="type-navigation-detail text-dialog-hint">{label}</dt>
      <dd className="mt-(--layout-xs) type-navigation-copy emphasis-strong figures-table text-white">{value}</dd>
    </div>
  );
}

function CacheStat({
  label,
  value,
  explanation,
}: {
  label: string;
  value: string;
  explanation: string;
}) {
  return (
    <div className="min-w-0">
      <dt className="type-navigation-detail text-dialog-hint">{label}</dt>
      <dd className="mt-(--layout-xs) type-navigation-copy emphasis-strong figures-table text-white">{value}</dd>
      <dd className="mt-(--layout-xs) text-pretty type-navigation-detail text-dialog-hint">{explanation}</dd>
    </div>
  );
}

// The grid above answers "how much"; this row answers "of what, for how long".
// It reuses the grid's dim-key/strong-value grammar so the two facts read as
// labelled data instead of one faint unlabelled sentence.
function Meta({ label, value, title }: { label: string; value: string; title?: string }) {
  return (
    <div className="flex min-w-0 items-baseline gap-(--layout-compact)" title={title}>
      <dt className="shrink-0 type-navigation-detail text-dialog-hint">{label}</dt>
      <dd className="min-w-0 break-all type-navigation-detail emphasis-strong text-white">{value}</dd>
    </div>
  );
}

function compactCount(value?: number): string {
  const n = Number(value ?? 0);
  if (!Number.isFinite(n)) return '—';
  if (n < 1_000) return String(n);
  if (n < 1_000_000) return `${(n / 1_000).toFixed(n < 10_000 ? 1 : 0)}k`;
  if (n < 1_000_000_000) return `${(n / 1_000_000).toFixed(n < 10_000_000 ? 1 : 0)}M`;
  return `${(n / 1_000_000_000).toFixed(1)}B`;
}

// Sub-cent totals must not read as "$0.00" — a session that cost something is
// never free.
function formatUsd(value?: number): string {
  const n = Number(value ?? 0);
  if (!Number.isFinite(n) || n <= 0) return '$0';
  if (n < 0.01) return '<$0.01';
  if (n < 1_000) return `$${n.toFixed(2)}`;
  return `$${Math.round(n).toLocaleString()}`;
}

function formatDuration(value?: number): string {
  const ms = Number(value ?? 0);
  if (!Number.isFinite(ms) || ms <= 0) return '0s';
  const seconds = Math.round(ms / 1_000);
  if (seconds < 60) return `${seconds}s`;
  const minutes = seconds / 60;
  if (minutes < 60) return `${Math.round(minutes)}m`;
  const hours = minutes / 60;
  return hours < 24 ? `${hours.toFixed(1)}h` : `${(hours / 24).toFixed(1)}d`;
}

function UsageSources({ usage }: {
  usage: SessionUsageTotals;
}) {
  return (
    <>
      {usage.subagents && (
        <section aria-label="Subagents" className="mt-(--layout-lg) border-t border-edge-strong pt-(--layout-lg)">
          <h3 className="type-navigation-title emphasis-strong text-white">Subagents</h3>
          <p className="mt-(--layout-xs) type-navigation-detail text-dialog-hint">
            Every subagent below this session, at any depth.
          </p>
          <dl className="mt-(--layout-md) grid grid-cols-4 gap-x-(--layout-md) gap-y-(--layout-md)">
            <Stat
              label="Subagents"
              value={`${compactCount(usage.subagents.agent_count)} · ${compactCount(usage.subagents.active_count)} active`}
            />
            <Stat label="Calls" value={compactCount(usage.subagents.iteration_count)} />
            <Stat label="Total input" value={compactCount(usage.subagents.input_tokens)} />
            <Stat label="Total output" value={compactCount(usage.subagents.output_tokens)} />
            <Stat label="Subagent cost" value={formatUsd(usage.subagents.cost_usd)} />
          </dl>
        </section>
      )}
      {usage.extensions && (
        <section aria-label="Extensions" className="mt-(--layout-lg) border-t border-edge-strong pt-(--layout-lg)">
          <h3 className="type-navigation-title emphasis-strong text-white">Extensions</h3>
          <p className="mt-(--layout-xs) type-navigation-detail text-dialog-hint">
            Every extension child session below this session, at any depth.
          </p>
          <dl className="mt-(--layout-md) grid grid-cols-4 gap-x-(--layout-md) gap-y-(--layout-md)">
            <Stat label="Sessions" value={compactCount(usage.extensions.session_count)} />
            <Stat label="Calls" value={compactCount(usage.extensions.iteration_count)} />
            <Stat label="Total input" value={compactCount(usage.extensions.input_tokens)} />
            <Stat label="Total output" value={compactCount(usage.extensions.output_tokens)} />
            <Stat label="Extension cost" value={formatUsd(usage.extensions.cost_usd)} />
          </dl>
        </section>
      )}
      {(usage.subagents || usage.extensions) && (
        <dl className="mt-(--layout-lg) border-t border-edge-strong pt-(--layout-lg)">
          <Stat label="Total cost" value={formatUsd(usage.total_cost_usd)} />
        </dl>
      )}
    </>
  );
}
