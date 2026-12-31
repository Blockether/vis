import { Item } from '@/components/Item/Item';
import { useEffect, useRef, useState } from 'react';

import { applicantPath } from '@/lib/applicantQr';
import type { EnrollmentPrompt } from '@/lib/enrollment';
import { Button } from '@/components/Button/Button';
import { FormLabel } from '@/components/FormLabel/FormLabel';
import { Input } from '@/components/Input/Input';
import { Checkbox } from '@/components/Checkbox/Checkbox';

interface Props {
  prompt: EnrollmentPrompt;
  onClose: () => void;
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

  async function submit(storeLocally: boolean, displayName?: string) {
    if ((!prompt.existingIdentity && !storeLocally) || phase !== 'consent') return;
    setPhase('sending');
    const sent = await prompt.join({ enroll: true, storeLocally,
      ...(displayName !== undefined && { displayName: displayName.trim() || null }),
    });
    setPhase(previous => previous !== 'sending' ? previous : sent ? 'pending' : 'failed');
  }
  return { phase, dismiss, submit, heading, consent, join };
}

function invalidName(name?: string) {
  return name !== undefined && (/[\p{Cc}\p{Bidi_Control}\p{Zl}\p{Zp}]/u.test(name) ||
    (!!name.trim() && !/(?![\u115f\u1160\u3164\uffa0])[\p{L}\p{N}]/u.test(name)) ||
    new TextEncoder().encode(name).length > 256);
}

function Profile({ name, setName, invalid }: {
  name?: string; setName: (name: string) => void; invalid: boolean;
}) {
  if (name === undefined) return null;
  return (
    <>
      <FormLabel label="Display name" optional>
        <Input aria-label="Display name (optional)" value={name} onChange={event => setName(event.target.value)}
          maxLength={64} autoComplete="off" aria-invalid={invalid} />
      </FormLabel>
      <p>Joining shares this name with the inviter. Leave it blank to omit it.</p>
      {invalid && <p role="alert">Enter a name with a letter or number and no control characters.</p>}
    </>
  );
}

function Invitation({ prompt, onClose }: Props) {
  const [store, setStore] = useState(false);
  const existing = prompt.existingIdentity;
  const [name, setName] = useState(prompt.displayName);
  const invalid = invalidName(name);
  const { phase, dismiss, submit, heading, consent, join } = useInvitation(prompt);
  if (phase === 'closed') return null;
  const qr = phase === 'pending' ? prompt.pendingQr() : null;
  const path = qr && applicantPath(qr);
  return (
    <section aria-label="Invitation" className="flex min-w-0 flex-col gap-(--layout-gap) [overflow-wrap:anywhere]">
      <h2 ref={heading} tabIndex={-1} className="emphasis-strong">
        {phase === 'consent' ? 'Join ' : 'Invitation to '}<bdi>{prompt.machine}</bdi>
      </h2>
      <InvitationStatus phase={phase} inviter={prompt.inviter} ready={Boolean(path)} />
      {phase === 'consent' && existing && <p>Join with your existing identity on this device.</p>}
      {phase === 'consent' && existing && prompt.uncertainJoin && name === undefined && (
        <Button type="button" variant="outline" onClick={() => setName('')}>First time joining?</Button>
      )}
      {phase === 'consent' && <Profile name={name} setName={setName} invalid={invalid} />}
      {phase === 'consent' && !existing && (
        <Item leading={<Checkbox ref={consent} checked={store} onCheckedChange={setStore} />}>
          Create my identity and store my sign-in keys on this device.
        </Item>
      )}
      {path && <ApprovalCode path={path} />}
      {path && qr && <Button key={qr} copy={qr} label="Copy return code">Copy return code</Button>}
      {(phase === 'sending' || phase === 'pending') && <p>Closing this screen does not withdraw your request.</p>}
      <div className="flex flex-wrap gap-(--layout-gap)">
        {phase === 'consent' && <Button ref={join} type="button" disabled={(!existing && !store) || invalid} onClick={() => { heading.current?.focus(); submit(store, name); }}>Join</Button>}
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
      {(phase === 'failed' || (phase === 'pending' && !ready)) && <p role="alert">Could not confirm your request. Ask for a new invitation.</p>}
      {ready && <>Waiting for approval. Show this QR code to <bdi>{inviter}</bdi> or send them the return code. You don’t have access yet.</>}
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
