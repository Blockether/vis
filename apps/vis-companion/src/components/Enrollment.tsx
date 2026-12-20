import { useEffect, useRef, useState } from 'react';

import { applicantPath } from '../lib/applicantQr';
import type { EnrollmentPrompt } from '../lib/enrollment';
import { Button } from './ui/button';
import { Checkbox } from './ui/checkbox';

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
  useEffect(() => {
    mounted.current = true;
    let timer: ReturnType<typeof setTimeout>;
    function check() {
      const remaining = prompt.expiresAt - Date.now();
      if (remaining > 0) {
        timer = setTimeout(check, Math.min(remaining, 60_000));
      } else {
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
  return { phase, dismiss, submit };
}

function Invitation({ prompt, onClose }: Props) {
  const [store, setStore] = useState(false);
  const { phase, dismiss, submit } = useInvitation(prompt);
  if (phase === 'closed') return null;
  return (
    <section aria-label="Invitation" className="flex min-w-0 flex-col gap-(--layout-gap) [overflow-wrap:anywhere]">
      <h2 className="emphasis-strong">Join <bdi>{prompt.machine}</bdi></h2>
      <p>Invited by <bdi>{prompt.inviter}</bdi></p>
      {phase === 'consent' ? (
        <Checkbox checked={store} onCheckedChange={setStore}>
          Create my identity and store my sign-in keys on this device.
        </Checkbox>
      ) : <Status phase={phase} prompt={prompt} />}
      <div className="flex flex-wrap gap-(--layout-gap)">
        {phase === 'consent' && <Button type="button" disabled={!store} onClick={() => submit(store)}>Join</Button>}
        <Button type="button" variant="outline" onClick={() => { dismiss(); onClose(); }}>
          {phase === 'consent' ? 'Not now' : 'Close'}
        </Button>
      </div>
    </section>
  );
}

function Status({ phase, prompt }: Pick<Props, 'prompt'> & { phase: Phase }) {
  if (phase === 'expired') return <p role="status">Invitation expired. Ask for a new invitation.</p>;
  if (phase === 'sending') return <p role="status">Sending request…</p>;
  const qr = phase === 'pending' ? prompt.pendingQr() : null;
  const path = qr && applicantPath(qr);
  if (!path) return <p role="alert">Could not confirm your request. Ask for a new invitation.</p>;
  return (
    <>
      <p role="status">Waiting for approval. Show this code to your inviter. You don’t have access yet.</p>
      <svg role="img" aria-label="Approval QR code" viewBox="0 0 45 45" width="225" height="225"
        className="h-auto max-w-full" shapeRendering="crispEdges">
        <rect width="45" height="45" fill="white" />
        <path d={path} fill="black" />
      </svg>
    </>
  );
}
