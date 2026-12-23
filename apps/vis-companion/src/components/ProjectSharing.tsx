import { useRef, useState } from 'react';
import { Button } from './ui/button';
import { DotsIcon, FolderIcon, ShareIcon } from './icons';
import { HeaderTitle, SectionHeader } from './SessionNavigator';
import { DropdownMenu } from './ui/dropdown-menu';

type Access = {
  project: string;
  person: string;
  accept: () => Promise<void>;
  share: () => Promise<void>;
  withdraw: () => Promise<void>;
};

type Step = 'manage' | 'closed' | 'review' | 'shared' | 'confirm';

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
      <SectionHeader>
        <HeaderTitle name={<bdi>{project}</bdi>} mark={<FolderIcon open={step !== 'manage'} />} />
        <DropdownMenu
          label={`Actions for ${project}`}
          variant="band" align="end" icon={<DotsIcon className="size-3.5" />}
          disabled={busy || step === 'confirm' || step === 'review'}
          items={[{ id: 'sharing', label: step === 'shared' ? `Stop sharing with ${person}` : 'Manage sharing', icon: <ShareIcon /> }]}
          onSelect={() => {
            if (step === 'shared') move('confirm');
            else if (step === 'closed') move('review');
            else if (step === 'manage') void submit();
          }}
        />
      </SectionHeader>
      {step === 'review' && (
        <>
          <p>{person} can read files in {project} if you share it. No write access, execution, history or sharing.</p>
          <Button disabled={busy} onClick={() => void submit()}>Share read-only with {person}</Button>
          <Button variant="outline" disabled={busy} onClick={() => move('closed')}>Cancel</Button>
        </>
      )}
      {step === 'shared' && <p>{project} · Read-only</p>}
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
