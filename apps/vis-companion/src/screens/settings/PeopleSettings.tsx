import { useEffect, useState, useSyncExternalStore } from 'react';
import { OwnerHome } from '../../components/OwnerHome';
import { Button } from '../../components/ui/button';
import { attachToSession, loadSigner } from '../../lib/identity-attach';
import { type Call, signIn } from '../../lib/identity-client';
import { people } from '../../lib/identity-people';
import { readerAt } from '../../lib/identity-transport';
import { createPeopleDecision, type Decide, dismissDecision, peopleDecision, subscribeDecision } from '../../lib/people-decisions';

type Access = { call: Call; module: WebAssembly.Module; decide: Decide };

/** A browser preference can show the tab, but only a live owner can manage People. */
export function PeopleSettings() {
  const [access, setAccess] = useState<Access | 'failed'>();
  const [round, setRound] = useState(0);
  const [source] = useState(() => ({}));
  const decision = useSyncExternalStore(subscribeDecision, peopleDecision);
  const pending = decision?.status === 'pending';
  // The initiating form already reports its own outcome.
  const result = decision && !pending && decision.source !== source ? decision : undefined;
  useEffect(() => {
    const controller = new AbortController();
    const { signal } = controller;
    async function enter(): Promise<Access> {
      const reader = readerAt(location.origin);
      if (!reader) throw new Error('No local owner');
      const module = await loadSigner();
      signal.throwIfAborted();
      const call = await signIn(module, signal);
      await people(call);
      if (reader !== readerAt(location.origin)) throw new Error('The active reader changed');
      return { call, module, decide: createPeopleDecision(module, reader, source) };
    }
    void enter().then(
      next => { if (!signal.aborted) setAccess(next); },
      () => { if (!signal.aborted) setAccess('failed'); },
    );
    return () => controller.abort();
  }, [round, source]);

  return <div className="px-(--layout-gutter) py-(--layout-md)">
    {access === 'failed' ? <div className="flex flex-wrap items-center gap-(--layout-gap)">
      <output>Could not sign in to People. Check the connection and your owner access.</output>
      <Button variant="outline" onClick={() => {
        setAccess(undefined);
        setRound(value => value + 1);
      }}>Try again</Button>
    </div> : access ? <>
      {pending && <output className="block">{{
        'member approval': 'Member approval in progress…',
        'member decline': 'Declining member request…',
        'device approval': 'Device approval in progress…',
      }[decision.kind]}</output>}
      {result && <div className="flex flex-wrap items-center gap-(--layout-gap)">
        <output>{{
          'member approval': result.status === 'done' ? 'Member added' : 'Could not confirm the member approval. Check People before trying again.',
          'member decline': result.status === 'done' ? 'Request declined' : 'Could not confirm the decline. Check People before trying again.',
          'device approval': result.status === 'done' ? 'Device added' : 'Could not confirm the device approval. Check My devices before trying again.',
        }[result.kind]}</output>
        <Button variant="outline" onClick={() => dismissDecision(result)}>Dismiss</Button>
      </div>}
      <OwnerHome {...access} machine={location.host} attach={attachToSession} decisionPending={pending} lastDecision={result} />
    </>
      : <output>Connecting…</output>}
  </div>;
}
