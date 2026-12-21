import { type ReactNode, useEffect, useRef, useState } from 'react';

import { applicantPath } from '../lib/applicantQr';
import type { EnrollmentPrompt } from '../lib/enrollment';
import { Button } from './ui/button';
import { Checkbox } from './ui/checkbox';

interface Props {
  prompt: EnrollmentPrompt;
  onClose: () => void;
  beforeConsent?: ReactNode;
}

type Phase = 'consent' | 'sending' | 'pending' | 'failed' | 'expired' | 'closed';

// A fresh prompt must never inherit consent, even for the same machine.
export function Enrollment(props: Props) {
  const [entry, setEntry] = useState({ prompt: props.prompt, key: 0 });
  if (entry.prompt !== props.prompt) {
    setEntry({ prompt: props.prompt, key: entry.key + 1 });
    return null;
  }
  return props.prompt.mode === 'person' ? <Invitation key={entry.key} {...props} /> : null;
}

function useInvitation(prompt: EnrollmentPrompt) {
  const [phase, setPhase] = useState<Phase>('consent');
  const mounted = useRef(false);
  const heading = useRef<HTMLHeadingElement>(null);
  const consent = useRef<HTMLButtonElement>(null);
  const join = useRef<HTMLButtonElement>(null);
  useEffect(() => {
    mounted.current = true;
    let timer: ReturnType<typeof setTimeout>;
    function check() {
      const remaining = prompt.expiresAt - Date.now();
      if (remaining > 0) {
        timer = setTimeout(check, Math.min(remaining, 60_000));
      } else {
        const active = document.activeElement;
        if (active && (active === consent.current || active === join.current)) heading.current?.focus();
        prompt.dismiss();
        setPhase(previous => previous === 'closed' ? previous : 'expired');
      }
    }
    check();
    return () => {
      clearTimeout(timer);
      mounted.current = false;
      // Strict Mode immediately replays the effect on the same instance.
      queueMicrotask(() => { if (!mounted.current) prompt.dismiss(); });
    };
  }, [prompt]);

  function dismiss() {
    prompt.dismiss();
    setPhase('closed');
  }

  async function submit(storeLocally: boolean) {
    if (!storeLocally || phase !== 'consent') return;
    setPhase('sending');
    const sent = await prompt.join({ enroll: true, storeLocally });
    setPhase(previous => previous !== 'sending' ? previous : sent ? 'pending' : 'failed');
  }
  return { phase, dismiss, submit, heading, consent, join };
}

function Invitation({ prompt, onClose, beforeConsent }: Props) {
  const [store, setStore] = useState(false);
  const { phase, dismiss, submit, heading, consent, join } = useInvitation(prompt);
  if (phase === 'closed') return null;
  const qr = phase === 'pending' ? prompt.pendingQr() : null;
  const path = qr && applicantPath(qr);
  const failed = phase === 'failed' || (phase === 'pending' && !path);
  return (
    <section aria-label="Invitation" className="flex min-w-0 flex-col gap-(--layout-gap) [overflow-wrap:anywhere]">
      <h2 ref={heading} tabIndex={-1} className="emphasis-strong">
        {phase === 'consent' ? 'Join ' : 'Invitation to '}<bdi>{prompt.machine}</bdi>
      </h2>
      <InvitationStatus phase={phase} inviter={prompt.inviter} ready={Boolean(path)} />
      {phase === 'consent' && beforeConsent}
      {phase === 'consent' && (
        <Checkbox ref={consent} checked={store} onCheckedChange={setStore}>
          Create my identity and store my sign-in keys on this device.
        </Checkbox>
      )}
      {failed && <p role="alert">Could not confirm your request. Ask for a new invitation.</p>}
      {path && <ApprovalCode path={path} />}
      {(phase === 'sending' || phase === 'pending') && <p>Closing this screen does not withdraw your request.</p>}
      <div className="flex flex-wrap gap-(--layout-gap)">
        {phase === 'consent' && <Button ref={join} type="button" disabled={!store} onClick={() => { heading.current?.focus(); submit(store); }}>Join</Button>}
        <Button type="button" variant="outline" onClick={() => { dismiss(); onClose(); }}>
          {phase === 'consent' ? 'Not now' : 'Close'}
        </Button>
      </div>
    </section>
  );
}

function InvitationStatus({ phase, inviter, ready }: { phase: Phase; inviter: string; ready: boolean }) {
  return (
    <div role="status" aria-atomic="true">
      {phase === 'consent' && <>Invited by <bdi>{inviter}</bdi></>}
      {phase === 'sending' && 'Sending request…'}
      {phase === 'expired' && 'Invitation expired. Ask for a new invitation.'}
      {ready && <>Waiting for approval. Show this QR code to <bdi>{inviter}</bdi>. You don’t have access yet.</>}
    </div>
  );
}

function ApprovalCode({ path }: { path: string }) {
  return (
    <svg role="img" aria-label="Approval QR code" viewBox="0 0 45 45" width="225" height="225"
      className="h-auto max-w-full" shapeRendering="crispEdges">
      <rect width="45" height="45" fill="white" />
      <path d={path} fill="black" />
    </svg>
  );
}
