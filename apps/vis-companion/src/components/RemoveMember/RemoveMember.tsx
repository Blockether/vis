import { useId, useRef, useState } from 'react';
import { CollapsibleContent, CollapsibleTrigger } from '@/components/Collapsible/Collapsible';
import { AppIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';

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

export function RemoveMember({ access, collapsible = false }: { access: Access; collapsible?: boolean }) {
  const [scope, setScope] = useState({ access, shown: { ...access }, key: 0 });
  if (!valid(access)) return null;
  if (scope.access !== access || !sameMember(access, scope.shown)) {
    // `access` can change in place, so each reset takes a new copy, never one that the compiler cached.
    setScope(({ key }) => ({ access, shown: { ...access }, key: key + 1 }));
    return null;
  }
  return <Removal collapsible={collapsible} key={scope.key} access={access} shown={scope.shown} />;
}

function Removal({ access, shown, collapsible }: { access: Access; shown: Access; collapsible: boolean }) {
  const people = useId();
  const details = useId();
  const [expanded, setExpanded] = useState(false);
  const [showDetails, setShowDetails] = useState(false);
  const [step, setStep] = useState<Step>('ready');
  const flight = useRef(false);
  const busy = step === 'pending';
  const { person, human, role, surface } = shown;

  async function submit() {
    if (step !== 'confirm' || flight.current || (collapsible && !expanded)) return;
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
    setShowDetails(false);
    flight.current = false;
  }

  const members = (
    <section aria-label="Gateway members" aria-busy={busy} className="flex flex-col gap-(--layout-gap) [overflow-wrap:anywhere]">
      {step !== 'removed' && (
        <ul aria-label="Gateway members">
          <li className="flex flex-col gap-(--layout-gap)">
            <bdi className="emphasis-label">{person ?? human}</bdi>
            <span>{role} · {surface}</span>
            {person && <div>
              <CollapsibleTrigger open={showDetails} aria-controls={details} onOpenChange={setShowDetails} disabled={busy}>
                Technical details
              </CollapsibleTrigger>
              <CollapsibleContent id={details} open={showDetails}>
                <dl><dt className="type-control-caption text-dialog-hint">Person ID</dt><dd>{human}</dd></dl>
              </CollapsibleContent>
            </div>}
            {step === 'confirm' || busy ? (
              <>
                <p>This member will be disconnected from this gateway immediately on all devices. Projects and files will be kept.</p>
                <Button nativeClick variant="danger" disabled={busy} onClick={() => void submit()}>Confirm removal</Button>
                <Button nativeClick variant="cancel" disabled={busy} onClick={() => { setShowDetails(false); setStep('ready'); }}>Cancel</Button>
              </>
            ) : (
              <Button nativeClick variant="danger" onClick={() => { setShowDetails(true); setStep('confirm'); }}>Remove access</Button>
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
  if (!collapsible) return members;
  return <>
    <CollapsibleTrigger open={expanded} aria-controls={people} disabled={busy} className="emphasis-strong text-white"
      onOpenChange={open => {
        // Keep the inert content at its full height while it folds. Reset before showing it again.
        if (open) {
          if (step === 'confirm') setStep('ready');
          setShowDetails(false);
        }
        setExpanded(open);
      }}>
      <AppIcon name="users" className="size-(--icon-row)" />
      People
    </CollapsibleTrigger>
    <CollapsibleContent id={people} open={expanded} className="pt-(--layout-sm)">{members}</CollapsibleContent>
  </>;
}
