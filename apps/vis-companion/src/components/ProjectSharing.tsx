import { useRef, useState } from 'react';
import { Button } from './ui/button';

type Access = {
  project: string;
  person: string;
  accept: () => Promise<void>;
  share: () => Promise<void>;
  withdraw: () => Promise<void>;
};

type Step = 'manage' | 'review' | 'shared' | 'confirm';

export function ProjectSharing({ access }: { access: Access }) {
  const [scope, setScope] = useState({ access, key: 0 });
  if (scope.access !== access) {
    setScope({ access, key: scope.key + 1 });
    return null;
  }
  return <SharingControls key={scope.key} access={access} />;
}

function SharingControls({ access }: { access: Access }) {
  const { project, person } = access;
  const [step, setStep] = useState<Step>('manage');
  const [message, setMessage] = useState('');
  const [busy, setBusy] = useState(false);
  const flight = useRef(false);

  function move(next: Step, status = '') {
    setStep(next);
    setMessage(status);
  }

  async function submit() {
    if (flight.current) return;
    flight.current = true;
    setBusy(true);
    setMessage('');
    try {
      if (step === 'manage') {
        await access.accept();
        move('review');
      } else if (step === 'review') {
        await access.share();
        move('shared', `Shared read-only with ${person}`);
      } else if (step === 'confirm') {
        await access.withdraw();
        move('review', `Stopped sharing with ${person}`);
      }
    } catch {
      setMessage('Sharing unavailable');
    }
    flight.current = false;
    setBusy(false);
  }

  return (
    <section aria-label="Project sharing" className="flex flex-col gap-(--layout-gap)">
      {step === 'manage' && (
        <Button disabled={busy} onClick={() => void submit()}>Manage {project}</Button>
      )}
      {step === 'review' && (
        <>
          <p>{person} can read files in {project} if you share it. No write access, execution, history or sharing.</p>
          <Button disabled={busy} onClick={() => void submit()}>Share read-only with {person}</Button>
        </>
      )}
      {step === 'shared' && (
        <>
          <p>{project} · Read-only</p>
          <Button onClick={() => move('confirm')}>Stop sharing with {person}</Button>
        </>
      )}
      {step === 'confirm' && (
        <>
          <p>Remove {person}’s read access to {project}?</p>
          <Button disabled={busy} onClick={() => void submit()}>Confirm stop sharing</Button>
          <Button disabled={busy} onClick={() => move('shared')}>Cancel</Button>
        </>
      )}
      <output>{message}</output>
    </section>
  );
}
