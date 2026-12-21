import React, { useEffect, useRef, useState } from 'react';
import { createRoot } from 'react-dom/client';
import jsQR from 'jsqr';
import '../src/index.css';
import { Enrollment } from '../src/components/Enrollment';
import { Input } from '../src/components/ui/input';
import { Button } from '../src/components/ui/button';
import { connectBrowser } from '../src/lib/browser-channel';

// Read both codes from the rendered pixels, not from the exchange payload.
function invitation(canvas, modules) {
  const width = Math.sqrt(modules.length);
  canvas.width = canvas.height = (width + 8) * 5;
  const ctx = canvas.getContext('2d');
  ctx.fillStyle = 'white';
  ctx.fillRect(0, 0, canvas.width, canvas.height);
  ctx.fillStyle = 'black';
  modules.forEach((dark, i) => {
    if (dark) ctx.fillRect((4 + i % width) * 5, (4 + Math.floor(i / width)) * 5, 5, 5);
  });
}
function scan(canvas) {
  const image = canvas.getContext('2d').getImageData(0, 0, canvas.width, canvas.height);
  return jsQR(image.data, image.width, image.height).data;
}
function response() {
  const canvas = document.createElement('canvas');
  canvas.width = canvas.height = 225;
  const ctx = canvas.getContext('2d');
  ctx.fillStyle = 'white';
  ctx.fillRect(0, 0, 225, 225);
  ctx.scale(5, 5);
  ctx.fillStyle = 'black';
  ctx.fill(new Path2D(document.querySelector('svg[aria-label="Approval QR code"] path').getAttribute('d')));
  return scan(canvas);
}

const hex = bytes => bytes.map(byte => byte.toString(16).padStart(2, '0')).join('');
function Details({ review: { name, ...ids }, machine }) {
  return <>
    <h3>Join request</h3>
    <p>Name supplied by applicant: <bdi>{name ?? 'Not provided'}</bdi></p>
    <p><bdi>{machine}</bdi> · Browser · Role: Member</p>
    <details><summary>Technical details</summary>
      <dl>{Object.entries(ids).map(([field, bytes]) =>
        <div key={field}><dt>{field}</dt><dd>{hex(bytes)}</dd></div>)}</dl>
    </details>
  </>;
}
const fallback = 'Name not provided';
function labelError(value) {
  if (/[\p{Cc}\p{Bidi_Control}\p{Zl}\p{Zp}]/u.test(value)) return 'Remove control or text direction characters.';
  if (value.trim() && !/(?![\u115f\u1160\u3164\uffa0])[\p{L}\p{N}]/u.test(value)) {
    return 'Include a letter or number, or leave this field empty.';
  }
  return '';
}
function NameField({ id, label, value, change, error }) {
  return <div>
    <label htmlFor={id}>{label} (optional)</label>
    <Input id={id} value={value} maxLength={64} autoComplete="off" onChange={event => change(event.target.value)}
      aria-invalid={Boolean(error)} aria-describedby={error ? `${id}-error` : undefined} />
    {error && <p id={`${id}-error`} role="alert">{error}</p>}
  </div>;
}
function Names({ names, change, invite }) {
  const person = labelError(names.person);
  const machine = labelError(names.machine);
  return <>
    <NameField id="inviter" label="Your display name" value={names.person} error={person}
      change={value => change({ ...names, person: value })} />
    <NameField id="gateway" label="Gateway name" value={names.machine} error={machine}
      change={value => change({ ...names, machine: value })} />
    <p>Changes apply to the next invitation. Bob will see both names.</p>
    <Button disabled={Boolean(person || machine)} onClick={invite}>New invitation</Button>
  </>;
}
const next = {
  ready: 'Owner · Create a test invitation', invite: 'Bob · Scan the invitation',
  join: 'Bob · Review the invitation', pending: 'Owner · Scan Bob’s response',
  review: 'Owner · Review the request before deciding', busy: 'Waiting for the test gateway…',
};

function Owner({ phase, done, names, setNames, invite, canvas, inspect, review, decide }) {
  const machine = names.machine.trim() || fallback;
  return (
      <article id="alice" tabIndex={-1} aria-label="Owner">
        <h2>Invitation · Owner</h2>
        {done && <p>{phase}</p>}
        {(done || phase === 'ready') && <Names names={names} change={setNames} invite={invite} />}
        {phase === 'invite' && <><p><bdi>{machine}</bdi> · Member</p><canvas aria-label="Invitation QR code" ref={canvas} /></>}
        {phase === 'join' && <p>Waiting for Bob’s response.</p>}
        {phase === 'pending' && <Button onClick={inspect}>Scan response</Button>}
        {review && <><Details review={review} machine={machine} />
          <p>Membership does not share a Space or private history.</p>
          <div className="actions"><Button disabled={phase !== 'review'} onClick={() => decide('approve')}>Approve</Button>
            <Button disabled={phase !== 'review'} variant="outline" onClick={() => decide('decline')}>Decline</Button></div></>}
      </article>
  );
}

function Preview({ module }) {
  const [names, setNames] = useState({ person: 'Alice', machine: 'Studio' });
  const [phase, setPhase] = useState('ready');
  const [offer, setOffer] = useState(null);
  const [prompt, setPrompt] = useState(null);
  const [review, setReview] = useState(null);
  const [seconds, setSeconds] = useState(0);
  const canvas = useRef(null);
  const field = useRef(null);
  // In-memory prefill lives only for this simulated applicant and window.
  const [lastName, setLastName] = useState('');
  const lease = useRef(null);
  const done = !next[phase];
  function finish(message) {
    if (lease.current?.signal.aborted) return;
    lease.current?.abort();
    setPhase('busy');
    setPrompt(null);
    setReview(null);
    setOffer(null);
    // The bridge serializes this cancellation before a new invitation.
    window.exchange('cancel').then(() => setPhase(message), () => setPhase('Channel closed. Restart the preview.'));
  }
  useEffect(() => {
    if (!offer) return;
    function tick() {
      const remaining = Math.ceil((offer.expiry - Date.now()) / 1000);
      if (remaining <= 0) finish('Invitation expired');
      else setSeconds(remaining);
    }
    tick();
    const timer = setInterval(tick, 250);
    return () => clearInterval(timer);
  }, [offer]);
  useEffect(() => {
    if (phase === 'invite') invitation(canvas.current, offer.modules);
    const bob = phase === 'invite' || phase === 'join';
    if (phase !== 'busy' && phase !== 'ready') {
      const target = document.getElementById(bob ? 'bob' : 'alice');
      target.focus({ preventScroll: true });
      target.scrollIntoView({ block: 'nearest' });
    }
  }, [phase, offer]);
  async function run(action) {
    setPhase('busy');
    try { await action(); } catch { finish('Request failed or expired'); }
  }
  async function invite() {
    lease.current = new AbortController();
    const data = await window.exchange({ invite: [names.person.trim() || null, names.machine.trim() || null] });
    setOffer(data);
    setPhase('invite');
  }
  async function join() {
    const { signal } = lease.current;
    let selected = null;
    const code = scan(canvas.current);
    const labels = await window.exchange({ read: [code, ...offer.labels] });
    if (signal.aborted) return;
    const entry = await connectBrowser(code, {
      scan: offer.link, mode: 'person', gatewayId: new Uint8Array(offer.id), gatewayEpoch: offer.epoch,
      expiresAt: offer.expiry, inviter: labels.person ?? fallback, machine: labels.machine ?? fallback, closed: signal,
      active: () => Date.now() < offer.expiry,
      begin: (...begin) => window.exchange({ begin }),
      apply: (...apply) => window.exchange({ apply }),
    }, module, () => selected);
    if (signal.aborted) return;
    if (!entry) throw new Error('Invalid invitation');
    setPrompt({ ...entry, async join(consent) {
      const name = field.current.value.trim();
      if (new TextEncoder().encode(name).length > 256 || labelError(name)) return false;
      selected = name || null;
      const sent = await entry.join(consent);
      if (sent && !signal.aborted) setLastName(name);
      return sent;
    } });
    setPhase('join');
  }
  useEffect(() => {
    if (phase !== 'join') return;
    const timer = setInterval(() => {
      if (prompt.pendingQr()) setPhase('pending');
    }, 100);
    return () => clearInterval(timer);
  }, [phase, prompt]);
  async function inspect() {
    const { signal } = lease.current;
    const data = await window.exchange({ scan: response() });
    if (signal.aborted) return;
    setReview(data);
    setPhase('review');
  }
  const decide = choice => run(async () => {
    setPrompt(null);
    setOffer(null);
    finish(await window.exchange({ [choice]: review.request }));
  });
  return <main className="sandbox">
    <header><strong>Simulation · no real access</strong><span>{offer && `${seconds}s`}</span></header>
    <h1 aria-live="polite">{next[phase] ?? phase}</h1>
    <div className="panels">
      <Owner phase={phase} done={done} names={names} setNames={setNames} canvas={canvas}
        invite={() => run(invite)} inspect={() => run(inspect)} review={review} decide={decide} />
      <article id="bob" tabIndex={-1} aria-label="Bob">
        <h2>Bob · Companion</h2>
        {done && <p>{phase}</p>}
        {phase === 'ready' && <p>Waiting for an invitation.</p>}
        {phase === 'invite' && <Button onClick={() => run(join)}>Scan invitation</Button>}
        {prompt && <Enrollment prompt={prompt} onClose={() => finish('Preview closed')} beforeConsent={
          <div>
            <label htmlFor="display-name">Display name (optional)</label>
            <Input ref={field} id="display-name" defaultValue={lastName} autoComplete="off" maxLength={64} aria-describedby="sharing" />
            <p id="sharing">The inviter will see this name with your request. You can leave it blank.</p>
          </div>
        } />}
      </article>
    </div>
    <p>Local test only. Scans read the codes on this page. Close the window to discard test data.</p>
  </main>;
}

WebAssembly.compileStreaming(fetch('/join.wasm')).then(module => {
  createRoot(document.getElementById('preview')).render(<Preview module={module} />);
});
