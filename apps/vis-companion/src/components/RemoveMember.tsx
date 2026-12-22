import { useRef, useState } from 'react';
import { Button } from './ui/button';

type Access = {
  person: string | null;
  human: string;
  role: 'Member';
  surface: 'Browser';
  remove: (human: string) => Promise<boolean>;
};
type Step = 'ready' | 'confirm' | 'pending' | 'failed' | 'removed';

function valid({ person, human, role, surface, remove }: Access) {
  return typeof human === 'string' && /^[a-f0-9]{64}$/.test(human) &&
    role === 'Member' && surface === 'Browser' && typeof remove === 'function' &&
    (person === null || (typeof person === 'string' && !!person.trim() && person.length <= 256 &&
      !/[\p{Cc}\p{Bidi_Control}\p{Zl}\p{Zp}]/u.test(person)));
}

function sameMember(access: Access, shown: Access) {
  return valid(access) && access.human === shown.human && access.person === shown.person &&
    access.remove === shown.remove;
}

export function RemoveMember({ access }: { access: Access }) {
  const [scope, setScope] = useState({ access, shown: { ...access }, key: 0 });
  if (!valid(access)) return null;
  if (scope.access !== access || !sameMember(access, scope.shown)) {
    setScope({ access, shown: { ...access }, key: scope.key + 1 });
    return null;
  }
  return <Removal key={scope.key} access={access} shown={scope.shown} />;
}

function Removal({ access, shown }: { access: Access; shown: Access }) {
  const [step, setStep] = useState<Step>('ready');
  const flight = useRef(false);
  const busy = step === 'pending';
  const { person, human, role, surface } = shown;

  async function submit() {
    if (step !== 'confirm' || flight.current) return;
    if (!sameMember(access, shown)) {
      setStep('failed');
      return;
    }
    flight.current = true;
    setStep('pending');
    try {
      if (await shown.remove(human) === true) setStep('removed');
      else setStep('failed');
    } catch {
      setStep('failed');
    }
    flight.current = false;
  }

  return (
    <section aria-label="Gateway members" aria-busy={busy} className="flex flex-col gap-(--layout-gap) [overflow-wrap:anywhere]">
      {step !== 'removed' && (
        <ul aria-label="Gateway members">
          <li className="flex flex-col gap-(--layout-gap)">
            <bdi className="emphasis-label">{person ?? human}</bdi>
            <span>{role} · {surface}</span>
            {person && <details open={step === 'confirm' || busy}>
              <summary>Technical details</summary>
              <dl><dt>Person ID</dt><dd>{human}</dd></dl>
            </details>}
            {step === 'confirm' || busy ? (
              <>
                <p>This member will be disconnected from this gateway immediately on all devices. Projects and files will be kept.</p>
                <Button nativeClick disabled={busy} onClick={() => void submit()}>Confirm removal</Button>
                <Button nativeClick variant="outline" disabled={busy} onClick={() => setStep('ready')}>Cancel</Button>
              </>
            ) : (
              <Button nativeClick onClick={() => setStep('confirm')}>Remove access</Button>
            )}
          </li>
        </ul>
      )}
      <output>
        {step === 'failed' && `Could not remove ${person ?? 'member'}`}
        {step === 'removed' && `${person ?? 'Member'} removed`}
      </output>
    </section>
  );
}
