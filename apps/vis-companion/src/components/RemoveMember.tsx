import { useRef, useState } from 'react';
import { Button } from './ui/button';

type Access = { person: string; remove: () => Promise<void> };
type Step = 'ready' | 'confirm' | 'pending' | 'failed' | 'removed';

export function RemoveMember({ access }: { access: Access }) {
  const [scope, setScope] = useState({ access, key: 0 });
  if (scope.access !== access) {
    setScope({ access, key: scope.key + 1 });
    return null;
  }
  return <Removal key={scope.key} access={access} />;
}

function Removal({ access }: { access: Access }) {
  const [step, setStep] = useState<Step>('ready');
  const flight = useRef(false);
  const busy = step === 'pending';
  const { person } = access;

  async function submit() {
    if (step !== 'confirm' || flight.current) return;
    flight.current = true;
    setStep('pending');
    try {
      await access.remove();
      setStep('removed');
    } catch {
      setStep('failed');
    }
    flight.current = false;
  }

  return (
    <section aria-label="Gateway members" aria-busy={busy} className="flex flex-col gap-(--layout-gap)">
      {(step === 'ready' || step === 'failed') && (
        <Button onClick={() => setStep('confirm')}>Remove {person}</Button>
      )}
      {(step === 'confirm' || busy) && (
        <>
          <p>{person} will lose access to this gateway on all devices. No data will be deleted.</p>
          <Button disabled={busy} onClick={() => void submit()}>Confirm removal</Button>
          <Button disabled={busy} onClick={() => setStep('ready')}>Cancel</Button>
        </>
      )}
      <output>
        {step === 'failed' && `Could not remove ${person}`}
        {step === 'removed' && `${person} removed`}
      </output>
    </section>
  );
}
