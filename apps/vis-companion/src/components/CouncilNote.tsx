import { useRef, useState } from 'react';
import { Button } from './ui/button';

type Invitation = { from: string; ticket: string };
type Access = {
  check: () => Promise<Invitation | null>;
  decide: (ticket: string, accept: boolean) => Promise<void>;
  open: () => Promise<string>;
};

export function CouncilNote({ access }: { access: Access }) {
  const [scope, replace] = useState({ access, key: 0 });
  if (scope.access !== access) {
    replace({ access, key: scope.key + 1 });
    return null;
  }
  return <Reader key={scope.key} access={access} />;
}

type State =
  | { step: 'check'; message?: string }
  | { step: 'decide'; invitation: Invitation }
  | { step: 'joined' }
  | { step: 'read'; text: string };

function Reader({ access }: { access: Access }) {
  const [state, setState] = useState<State>({ step: 'check' });
  const [busy, setBusy] = useState(false);
  const started = useRef(false);

  async function next(accept?: boolean): Promise<State> {
    if (state.step === 'check') {
      const invitation = await access.check();
      return invitation ? { step: 'decide', invitation } : { step: 'check', message: 'No pending invitations' };
    }
    if (state.step === 'decide' && accept !== undefined) {
      await access.decide(state.invitation.ticket, accept);
      return accept ? { step: 'joined' } : { step: 'check', message: 'Invitation declined' };
    }
    if (state.step === 'joined') return { step: 'read', text: await access.open() };
    return state;
  }

  async function run(accept?: boolean) {
    if (started.current) return;
    started.current = true;
    setBusy(true);
    const failure = state.step === 'check' ? 'Could not check invitations' : 'Could not confirm your choice';
    try {
      setState(await next(accept));
    } catch {
      if (state.step === 'joined') setState({ step: 'read', text: 'Note unavailable' });
      else setState({ step: 'check', message: failure });
    }
    started.current = false;
    setBusy(false);
  }

  return (
    <section aria-label="Council" aria-busy={busy} className="flex flex-col gap-(--layout-gap)">
      {state.step === 'check' && <>
        {state.message && <output>{state.message}</output>}
        <Button disabled={busy} onClick={() => void run()}>Check invitations</Button>
      </>}
      {state.step === 'decide' && <>
        <p className="break-words"><bdi>{state.invitation.from}</bdi> invited you to Council.</p>
        <p>Joining connects your current session to Council. Your prior history stays private.</p>
        <div className="flex flex-wrap gap-(--layout-gap)">
          <Button disabled={busy} onClick={() => void run(true)}>Join Council</Button>
          <Button disabled={busy} onClick={() => void run(false)}>Decline</Button>
        </div>
      </>}
      {state.step === 'joined' && (
        <Button disabled={busy} onClick={() => void run()}>Open shared note</Button>
      )}
      {state.step === 'read' && <output className="whitespace-pre-wrap break-all">{state.text}</output>}
    </section>
  );
}
