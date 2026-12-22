import { useId, useRef, useState } from 'react';
import { EditableNameField } from './SessionNavigator';
import { Button } from './ui/button';

export type ManagedProjectAccess = {
  create: (name: string) => Promise<{ id: string; name: string }>;
};

// Match the gateway's managed project display name and UTF-8 byte limit.
function valid(name: string) {
  return !!name && name.trim() === name && name !== '.' && name !== '..' &&
    !/[/:\\\p{Cc}]/u.test(name) && new TextEncoder().encode(name).length <= 255;
}

function matches(result: { id: string; name: string }, name: string) {
  return result.name === name && typeof result.id === 'string' && !!result.id;
}

export function ManagedProjects({ access }: { access?: ManagedProjectAccess }) {
  const [scope, setScope] = useState({ access, create: access?.create, key: 0 });
  if (scope.access !== access || scope.create !== access?.create) {
    setScope({ access, create: access?.create, key: scope.key + 1 });
    return null;
  }
  if (!access || typeof scope.create !== 'function') return null;
  return <Creator key={scope.key} create={scope.create} />;
}

function Creator({ create }: ManagedProjectAccess) {
  const field = useId();
  const [draft, setDraft] = useState<string | null>(null);
  const [created, setCreated] = useState('');
  const [step, setStep] = useState<'ready' | 'pending' | 'failed'>('ready');
  const flight = useRef(false);
  const acceptable = draft !== null && valid(draft);
  const busy = step === 'pending';

  function edit(value: string | null) {
    if (flight.current) return;
    setStep('ready');
    setDraft(value);
    setCreated('');
  }

  async function submit() {
    if (flight.current || !draft || !acceptable) return;
    flight.current = true;
    setStep('pending');
    try {
      const result = await create(draft);
      if (matches(result, draft)) {
        setDraft(null);
        setCreated(result.name);
        setStep('ready');
      } else {
        setStep('failed');
      }
    } catch {
      setStep('failed');
    }
    flight.current = false;
  }

  return (
    <section aria-label="Private projects" aria-busy={busy} className="flex flex-col gap-(--layout-gap) [overflow-wrap:anywhere]">
      {draft === null ? (
        <Button nativeClick onClick={() => edit('')}>New private project</Button>
      ) : (
        <form className="flex flex-col gap-(--layout-gap)" onSubmit={(event) => {
          event.preventDefault();
          void submit();
        }}>
          <label htmlFor={field} className="flex flex-col gap-(--layout-compact)">
            Project name
            <span className="border border-edge-strong p-(--layout-sm) focus-within:ring-1">
              <EditableNameField
                id={field} fit="track" face="type-navigation-title" autoFocus autoComplete="off"
                value={draft} disabled={busy} aria-invalid={!!draft && !acceptable}
                onChange={(event) => edit(event.target.value)}
                onKeyDown={(event) => {
                  if (event.key === 'Escape' && !event.nativeEvent.isComposing) edit(null);
                }}
              />
            </span>
          </label>
          {draft && !acceptable && <p>Use a name without paths or extra spaces, up to 255 UTF-8 bytes.</p>}
          <Button nativeClick type="submit" disabled={busy || !acceptable}>Create project</Button>
          <Button nativeClick type="button" variant="outline" disabled={busy} onClick={() => edit(null)}>Cancel</Button>
        </form>
      )}
      <output>
        {step === 'failed' && 'Could not create project'}
        {created && <><span>Private project created</span> <bdi className="emphasis-label">{created}</bdi></>}
      </output>
    </section>
  );
}
