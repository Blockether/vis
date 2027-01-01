import { type FormEvent, useEffect, useRef, useState } from 'react';
import { IdentityLogout } from '@/scenes/IdentityHome/IdentityLogout';
import { LOGIN_BOUNDARY, loginBoundary, signedOut } from '@/lib/identity-transport';
import { openPeopleSettings } from '@/lib/identity-attach';
import { isPersonInvitation, type EnrollmentPrompt } from '@/lib/enrollment';
import { addDevice, type Call, claimGateway, joinGateway, pinnedGateway, Refused, saveRole, signIn } from '@/lib/identity-client';
import { deviceSecret, identityLink, isElsewhere } from '@/lib/identity-link';
import { people, workspaceRole } from '@/lib/identity-people';
import { Enrollment } from '@/components/Enrollment/Enrollment';
import { MemberHome } from '@/scenes/MemberHome/MemberHome';
import { Button } from '@/components/Button/Button';
import { Input } from '@/components/Input/Input';

type Signer = () => Promise<WebAssembly.Module>;
type View =
  | { phase: 'busy' | 'signed-out' | 'link' | 'refused' | 'failed' | 'elsewhere' }
  | { phase: 'add'; secret: string }
  | { phase: 'waiting'; number: string }
  | { phase: 'invited'; prompt: EnrollmentPrompt }
  | { phase: 'owner' }
  | { phase: 'member' | 'guest'; call: Call };

/** Log in with the keys of this browser. Only the owner may list people. */
async function enter(signer: Signer, signal: AbortSignal, interactive = false): Promise<View> {
  if (!pinnedGateway()) return { phase: 'link' };
  const call = await signIn(await signer(), signal, undefined, interactive ? 'interactive' : 'automatic');
  try {
    await people(call);
    saveRole('owner');
    return { phase: 'owner' };
  } catch (error) {
    if (!(error instanceof Refused)) throw error;
  }
  // A refusal alone says nothing about Personal. Only a live role selects the workspace.
  const phase = await workspaceRole(call);
  // The machine UI treats all non-owners as restricted, including guests.
  saveRole('member');
  return { phase, call };
}

/** The link is a secret. Keep it out of the address bar and of every message. */
async function follow(link: string, signer: Signer, signal: AbortSignal): Promise<View> {
  if (isPersonInvitation(link)) {
    const prompt = await joinGateway(await signer(), link, signal);
    return prompt ? { phase: 'invited', prompt } : { phase: 'failed' };
  }
  await claimGateway(await signer(), link, signal);
  return enter(signer, signal, true);
}

function OwnerHandoff() {
  const [failed, setFailed] = useState(false);
  const [round, setRound] = useState(0);
  useEffect(() => {
    const controller = new AbortController();
    void openPeopleSettings(controller.signal).catch(() => {
      if (!controller.signal.aborted) setFailed(true);
    });
    return () => controller.abort();
  }, [round]);
  return failed ? <>
    <output>Could not open People settings.</output>
    <Button variant="outline" onClick={() => {
      setFailed(false);
      setRound(value => value + 1);
    }}>Try again</Button>
  </> : <output>Opening People settings…</output>;
}

/** Enrollment and workspace access for the gateway that serves this page. */
export function IdentityHome({ signer, invite = null }: { signer: Signer; invite?: string | null }) {
  const secret = invite && deviceSecret(invite);
  // A page must not join a device to a gateway before the person says so.
  const [view, setView] = useState<View>(() => signedOut() && !invite ? { phase: 'signed-out' }
    : invite && !secret && !isPersonInvitation(invite) ? { phase: 'link' }
    : secret ? { phase: 'add', secret } : { phase: 'busy' });
  const [round, setRound] = useState(0);
  // An owner link works once, so it waits in the field for the person.
  const [link, setLink] = useState(invite && !secret && !isPersonInvitation(invite) ? invite : '');
  const lease = useRef<AbortController | null>(null);
  const signInRequested = useRef(false);
  useEffect(() => {
    const epoch = loginBoundary();
    if (!epoch.startsWith('closing:')) return;
    // The initiating tab may have gone away. Allow the lock and request
    // deadlines to pass, then recover locally without claiming revocation.
    const timer = setTimeout(() => {
      if (loginBoundary() !== epoch) return;
      localStorage.setItem(LOGIN_BOUNDARY, `unknown:${crypto.randomUUID()}`);
      location.reload();
    }, 45_000);
    return () => clearTimeout(timer);
  }, []);
  useEffect(() => {
    const controller = new AbortController();
    lease.current = controller;
    if (round === 0 && (secret || (signedOut() && (!invite || !isPersonInvitation(invite))))) return () => controller.abort();
    const invited = round === 0 && invite && isPersonInvitation(invite) ? invite : null;
    const interactive = signInRequested.current;
    signInRequested.current = false;
    (invited ? follow(invited, signer, controller.signal) : enter(signer, controller.signal, interactive))
      .then(next => { if (!controller.signal.aborted) setView(next); })
      .catch(() => { if (!controller.signal.aborted) setView({ phase: invited ? 'failed' : 'refused' }); });
    return () => controller.abort();
  }, [signer, round, invite, secret]);

  function retry() {
    signInRequested.current = view.phase === 'refused' || view.phase === 'signed-out';
    setView({ phase: 'busy' });
    setRound(round + 1);
  }
  function add(code: string) {
    const signal = lease.current?.signal;
    if (!signal) return;
    setView({ phase: 'busy' });
    void (async (): Promise<View> => {
      const { number, approved } = await addDevice(await signer(), code, signal);
      if (!signal.aborted) setView({ phase: 'waiting', number });
      await approved();
      return enter(signer, signal);
    })().catch((): View => ({ phase: 'failed' })).then(next => { if (!signal.aborted) setView(next); });
  }
  function submit(event: FormEvent) {
    event.preventDefault();
    const signal = lease.current?.signal;
    const text = link.trim();
    if (!signal || !text) return;
    setLink('');
    const code = deviceSecret(text);
    if (code) {
      if (isElsewhere(text, location.origin)) setView({ phase: 'elsewhere' });
      else add(code);
      return;
    }
    setView({ phase: 'busy' });
    void follow(identityLink(text) ?? text, signer, signal).catch((): View => ({ phase: 'failed' }))
      .then(next => { if (!signal.aborted) setView(next); });
  }

  if (view.phase === 'owner') return <OwnerHandoff />;
  if ('call' in view) return <div className="grid gap-(--layout-md)">
    <IdentityLogout />
    <MemberHome key={view.phase} call={view.call} guest={view.phase === 'guest'} />
  </div>;
  if ('prompt' in view) return <Enrollment prompt={view.prompt} onClose={() => signedOut() ? setView({ phase: 'signed-out' }) : retry()} />;
  if ('secret' in view) {
    return <main className="mx-auto flex min-w-0 max-w-2xl flex-col gap-(--layout-md) [overflow-wrap:anywhere]">
      <h1 className="type-navigation-title"><bdi>{location.host}</bdi></h1>
      <p>Add this device to your gateway? You’ll need to confirm the pairing.</p>
      <Button nativeClick className="self-start" onClick={() => add(view.secret)}>Add this device</Button>
    </main>;
  }
  if ('number' in view) {
    return <main className="mx-auto flex min-w-0 max-w-2xl flex-col gap-(--layout-md) [overflow-wrap:anywhere]">
      <h1 className="type-navigation-title"><bdi>{location.host}</bdi></h1>
      <p>Type these six digits in the terminal that displayed the pairing link.</p>
      <p>If the link came from another browser, compare the numbers there and approve only if they match.</p>
      <output aria-label="Number" className="type-navigation-title">{view.number}</output>
      <output>Waiting for approval (up to one minute)…</output>
    </main>;
  }
  if (view.phase === 'signed-out' && loginBoundary().startsWith('closing:')) return <output>Signing out…</output>;
  if (view.phase === 'signed-out') return <main className="mx-auto grid max-w-2xl gap-(--layout-md)">
    <h1 className="type-navigation-title"><bdi>{location.host}</bdi></h1>
    <output>{loginBoundary().startsWith('unknown:')
      ? 'Signed out locally. The gateway did not confirm sign-out.'
      : 'Signed out on this browser.'}</output>
    <Button nativeClick className="justify-self-start" onClick={retry}>Sign in</Button>
  </main>;
  if (view.phase === 'busy') return <output>Connecting…</output>;
  return <main className="mx-auto flex min-w-0 max-w-2xl flex-col gap-(--layout-md) [overflow-wrap:anywhere]">
    <h1 className="type-navigation-title"><bdi>{location.host}</bdi></h1>
    {view.phase === 'refused' && <>
      <output>Could not sign in. The owner may not have approved this browser yet.</output>
      <Button nativeClick variant="outline" onClick={retry}>Try again</Button>
    </>}
    {view.phase === 'elsewhere' && <output>This link opens another address. Open it in the browser instead.</output>}
    {view.phase === 'failed' && <output>Could not use this link. Ask for a new one.</output>}
    <form className="flex flex-col gap-(--layout-gap)" onSubmit={submit}>
      <label htmlFor="identity-link">Owner link or invitation</label>
      <Input id="identity-link" type="password" autoComplete="off" value={link}
        onChange={event => setLink(event.target.value)} />
      <Button type="submit" disabled={!link.trim()}>Continue</Button>
    </form>
  </main>;
}
