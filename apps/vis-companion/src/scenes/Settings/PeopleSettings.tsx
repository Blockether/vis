import { useEffect, useState, useSyncExternalStore } from 'react';
import { IdentityLogout } from '@/scenes/IdentityHome/IdentityLogout';
import { MemberHome } from '@/scenes/MemberHome/MemberHome';
import { OwnerHome } from '@/scenes/OwnerHome/OwnerHome';
import { Button } from '@/components/Button/Button';
import { attachToSession, loadSigner } from '@/lib/identity-attach';
import { type Call, signIn } from '@/lib/identity-client';
import { ownIdentity, people } from '@/lib/identity-people';
import { readerAt } from '@/lib/identity-transport';
import { createPeopleDecision, type Decide, dismissDecision, peopleDecision, subscribeDecision } from '@/lib/people-decisions';

import { PeopleSpaces } from './PeopleSpaces';

type Identity = Awaited<ReturnType<typeof ownIdentity>>;
export type PeopleRole = 'owner' | 'member';
type Props = { role: PeopleRole; onClose?: () => void };
type Access = { call: Call } & (
  | { kind: 'owner'; module: WebAssembly.Module; decide: Decide }
  | { kind: 'member'; identity: Identity }
);

/** The local preference shows the tab. Live identity requests decide what it can display. */
export function PeopleSettings({ role, onClose }: Props) {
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
      if (!reader) throw new Error('No local identity');
      const module = await loadSigner();
      signal.throwIfAborted();
      const call = await signIn(module, signal);
      const next: Access = role === 'owner'
        ? await people(call).then(() => ({ kind: 'owner', call, module, decide: createPeopleDecision(module, reader, source) }))
        : await ownIdentity(call).then(identity => {
          if (identity.role === 'Owner') throw new Error('The active role changed');
          return { kind: 'member', call, identity };
        });
      if (reader !== readerAt(location.origin)) throw new Error('The active reader changed');
      return next;
    }
    void enter().then(
      next => { if (!signal.aborted) setAccess(next); },
      () => { if (!signal.aborted) setAccess('failed'); },
    );
    return () => controller.abort();
  }, [role, round, source]);

  return <div className="px-(--layout-gutter) py-(--layout-md)">
    {access === 'failed' ? <div className="flex flex-wrap items-center gap-(--layout-gap)">
      <output>Could not sign in to People. Check the connection and your access.</output>
      <Button variant="outline" onClick={() => {
        setAccess(undefined);
        setRound(value => value + 1);
      }}>Try again</Button>
      <IdentityLogout />
    </div> : access ? <div className="grid gap-(--layout-lg)">
      {access.kind === 'member' ? <>
        <Profile identity={access.identity} />
        <section aria-label="My devices">
          <h2 className="type-navigation-title">My devices</h2>
          <p>This browser is signed in.</p>
        </section>
        <MemberHome call={access.call} guest={access.identity.role === 'Guest'} onOpenSessions={() => {
          onClose?.();
          location.hash = '#/';
        }} />
      </> : <>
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
        <OwnerProfile call={access.call} />
        <OwnerHome {...access} machine={location.host} attach={attachToSession} decisionPending={pending} lastDecision={result} />
      </>}
      <PeopleSpaces onOpen={onClose} />
    </div>
      : <output>Connecting…</output>}
  </div>;
}

function Profile({ identity }: { identity: Identity | 'failed' | undefined }) {
  return <section aria-label="My profile" className="min-w-0 [overflow-wrap:anywhere]">
    <h2 className="type-navigation-title">My profile</h2>
    {!identity ? <output>Loading profile…</output> : identity === 'failed' ? <output>Could not load your profile.</output> :
      <p>{identity.role} · <bdi>{identity.id}</bdi></p>}
    <IdentityLogout />
  </section>;
}

function OwnerProfile({ call }: { call: Call }) {
  const [identity, setIdentity] = useState<Identity | 'failed'>();
  useEffect(() => {
    let live = true;
    ownIdentity(call).then(
      next => { if (live) setIdentity(next); },
      () => { if (live) setIdentity('failed'); },
    );
    return () => { live = false; };
  }, [call]);
  return <Profile identity={identity} />;
}
