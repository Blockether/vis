import { useRef, useState } from 'react';
import { Button } from '@/components/Button/Button';
import { DotsIcon, FolderIcon, ShareIcon } from '@/components/Icons/Icons';
import { HeaderTitle } from '@/components/HeaderTitle/HeaderTitle';
import { SectionHeader } from '@/components/SectionHeader/SectionHeader';
import { DropdownMenu } from '@/components/DropdownMenu/DropdownMenu';

type Access = {
  project: string;
  person: string;
  /** The gateway already reports this share. */
  shared: boolean;
  files: boolean;
  setFiles: (allow: boolean) => Promise<void>;
  share: () => Promise<void>;
  withdraw: () => Promise<void>;
};

type Step = 'closed' | 'review' | 'shared' | 'files' | 'confirm';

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
  const [step, setStep] = useState<Step>(access.shared ? 'shared' : 'closed');
  const [files, setFiles] = useState(access.files);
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
      if (step === 'review') {
        await access.share();
        setFiles(false);
        move('shared', `Shared read-only with ${person}`);
      } else if (step === 'confirm') {
        await access.withdraw();
        setFiles(false);
        move('review', `Stopped sharing with ${person}`);
      } else if (step === 'files' || (step === 'shared' && files)) {
        const allow = step === 'files';
        await access.setFiles(allow);
        setFiles(allow);
        move('shared', allow ? 'File access granted until restart' : 'File access stopped');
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
        <HeaderTitle name={<bdi>{project}</bdi>} mark={<FolderIcon open={step !== 'closed'} />} />
        <DropdownMenu
          label={`Actions for ${project}`}
          variant="band" align="end" icon={<DotsIcon className="size-(--icon-action)" />}
          disabled={busy || (step !== 'closed' && step !== 'shared')}
          items={[{ id: 'sharing', label: step === 'shared' ? `Stop sharing with ${person}` : 'Manage sharing', icon: <ShareIcon /> }]}
          onSelect={() => {
            if (step === 'shared') move('confirm');
            else if (step === 'closed') move('review');
          }}
        />
      </SectionHeader>
      {step === 'review' && (
        <>
          <p>{person} can read the sessions and their history in {project} if you share it. No files, write access, execution or sharing.</p>
          <Button disabled={busy} onClick={() => void submit()}>Share read-only with {person}</Button>
          <Button variant="cancel" disabled={busy} onClick={() => move('closed')}>Cancel</Button>
        </>
      )}
      {step === 'shared' && (
        <>
          <p>{project} · Read-only</p>
          <p>{files ? 'Files shared until the gateway restarts' : 'Sessions and history only'}</p>
          {files
            ? <Button variant="outline" disabled={busy} onClick={() => void submit()}>Stop sharing files</Button>
            : <Button variant="outline" disabled={busy} onClick={() => move('files')}>Share files…</Button>}
        </>
      )}
      {step === 'files' && (
        <>
          <p>{person} can read and download files in {project} until the gateway restarts. Downloaded copies stay with {person}.</p>
          <Button disabled={busy} onClick={() => void submit()}>Share files with {person}</Button>
          <Button variant="cancel" disabled={busy} onClick={() => move('shared')}>Cancel</Button>
        </>
      )}
      {step === 'confirm' && (
        <>
          <p>Remove {person}’s access to sessions and files in {project}?</p>
          <Button disabled={busy} onClick={() => void submit()}>Confirm stop sharing</Button>
          <Button variant="cancel" disabled={busy} onClick={() => move('shared')}>Cancel</Button>
        </>
      )}
      <output>{message}</output>
    </section>
  );
}
