import { useEffect, useRef, useState } from 'react';
import { Button } from './ui/button';

export type ResultGrant = {
  provider: string;
  expires_at: number;
  run: () => Promise<{ activations: number; model_calls: number }>;
  revoke?: () => Promise<boolean>;
};

type State = 'ready' | 'checking' | 'revoking' | 'revoked' | 'expired' | 'failed' | 'unknown' | number;

function Receipt({ count }: { count: number }) {
  const [expanded, setExpanded] = useState(false);
  return <>
    <output>Check complete</output>
    <Button variant="link" aria-expanded={expanded} onClick={() => setExpanded(!expanded)}>Activity</Button>
    {expanded && <div>
      <p>{count} {count === 1 ? 'activation' : 'activations'}</p>
      <p>0 model calls</p>
    </div>}
  </>;
}

function valid(grant: ResultGrant) {
  return typeof grant.provider === 'string' && !!grant.provider.trim() && grant.provider.length <= 128 &&
    !/[\p{Cc}\p{Bidi_Control}\p{Zl}\p{Zp}]/u.test(grant.provider) && typeof grant.run === 'function' &&
    (grant.revoke === undefined || typeof grant.revoke === 'function') &&
    Number.isSafeInteger(grant.expires_at) && grant.expires_at <= 8640000000000000;
}

async function invoke(grant: ResultGrant, revoke: boolean): Promise<State> {
  try {
    if (revoke) return await grant.revoke?.() === true ? 'revoked' : 'unknown';
    const result = await grant.run();
    if (result.model_calls === 0 && Number.isSafeInteger(result.activations) && result.activations >= 0) {
      return result.activations;
    }
  } catch {
    // A denied call may include private provider details.
  }
  return revoke ? 'unknown' : 'failed';
}

function useGrant(grant: ResultGrant) {
  const expiry = grant.expires_at;
  const [state, setState] = useState<State>(() => Date.now() >= expiry ? 'expired' : 'ready');
  const pending = useRef(false);
  useEffect(() => {
    let timer: ReturnType<typeof setTimeout>;
    function schedule() {
      const remaining = expiry - Date.now();
      if (remaining <= 0) setState('expired');
      else timer = setTimeout(schedule, Math.min(remaining, 2147483647));
    }
    schedule();
    return () => clearTimeout(timer);
  }, [expiry]);

  async function submit(revoke: boolean) {
    if (pending.current) return;
    if (Date.now() >= expiry) {
      setState('expired');
      return;
    }
    pending.current = true;
    setState(revoke ? 'revoking' : 'checking');
    const result = await invoke(grant, revoke);
    setState(Date.now() >= expiry ? 'expired' : result);
    pending.current = false;
  }
  return { state, submit };
}

export function CheckResult({ grant, filename }: { grant: ResultGrant; filename: string }) {
  if (!valid(grant)) return null;
  return <Check grant={grant} filename={filename} />;
}

function Check({ grant, filename }: { grant: ResultGrant; filename: string }) {
  const { state, submit } = useGrant(grant);
  if (state === 'expired') return null;
  if (state === 'revoked') return <output>Access revoked</output>;
  if (state === 'unknown') return <output>Could not confirm revocation</output>;
  if (state === 'failed') return <output>Check unavailable</output>;
  const busy = state === 'checking' || state === 'revoking';
  const expiry = new Date(grant.expires_at);
  return (
    <section aria-label="Direct check" className="flex flex-col gap-(--layout-gap) [overflow-wrap:anywhere]">
      <p>Provider · <bdi>{grant.provider}</bdi></p>
      <p>Only {filename}</p>
      <p>Expires <time dateTime={expiry.toISOString()}>{expiry.toLocaleString()}</time></p>
      {typeof state === 'number' ? <Receipt count={state} /> :
        <Button disabled={busy} onClick={() => void submit(false)}>Check result</Button>}
      {state === 'checking' && <output>Checking result…</output>}
      {grant.revoke && <Button variant="outline" disabled={busy} onClick={() => void submit(true)}>Revoke access</Button>}
      {state === 'revoking' && <output>Revoking access…</output>}
    </section>
  );
}
