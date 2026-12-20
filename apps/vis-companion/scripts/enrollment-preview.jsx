import React, { useEffect, useRef, useState } from 'react';
import { createRoot } from 'react-dom/client';
import jsQR from 'jsqr';
import '../src/index.css';
import { Enrollment } from '../src/components/Enrollment';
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
function Details({ review }) {
  return <dl>{Object.entries(review).map(([field, bytes]) =>
    <div key={field}><dt>{field}</dt><dd>{hex(bytes)}</dd></div>)}</dl>;
}
const next = {
  ready: 'Alice · Create a test invitation', invite: 'Bob · Scan Alice’s invitation',
  join: 'Bob · Review the invitation', pending: 'Alice · Scan Bob’s response',
  review: 'Alice · Review the request before deciding', busy: 'Waiting for the test gateway…',
};

function Preview({ module }) {
  const [phase, setPhase] = useState('ready');
  const [offer, setOffer] = useState(null);
  const [prompt, setPrompt] = useState(null);
  const [review, setReview] = useState(null);
  const [seconds, setSeconds] = useState(0);
  const canvas = useRef(null);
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
    const data = await window.exchange('invite');
    setOffer(data);
    setPhase('invite');
  }
  async function join() {
    const { signal } = lease.current;
    const entry = await connectBrowser(scan(canvas.current), {
      scan: offer.link, mode: 'person', gatewayId: new Uint8Array(offer.id), gatewayEpoch: offer.epoch,
      expiresAt: offer.expiry, inviter: 'Alice', machine: 'Studio', closed: signal,
      active: () => Date.now() < offer.expiry,
      begin: (...begin) => window.exchange({ begin }),
      apply: (...apply) => window.exchange({ apply }),
    }, module);
    if (!entry || signal.aborted) throw new Error('Invalid invitation');
    setPrompt(entry);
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
      <article id="alice" tabIndex={-1} aria-label="Alice">
        <h2>Alice · Owner</h2>
        {done && <p>{phase}</p>}
        {(done || phase === 'ready') && <Button onClick={() => run(invite)}>New invitation</Button>}
        {phase === 'invite' && <><p>Studio · Member</p><canvas aria-label="Invitation QR code" ref={canvas} /></>}
        {phase === 'join' && <p>Waiting for Bob’s response.</p>}
        {phase === 'pending' && <Button onClick={() => run(inspect)}>Scan response</Button>}
        {review && <><p>Studio · Member · Interactive browser</p>
          <p>Membership does not share a Space or private history.</p>
          <Details review={review} />
          <div className="actions"><Button disabled={phase !== 'review'} onClick={() => decide('approve')}>Approve</Button>
            <Button disabled={phase !== 'review'} variant="outline" onClick={() => decide('decline')}>Decline</Button></div></>}
      </article>
      <article id="bob" tabIndex={-1} aria-label="Bob">
        <h2>Bob · Companion</h2>
        {done && <p>{phase}</p>}
        {phase === 'ready' && <p>Waiting for Alice’s invitation.</p>}
        {phase === 'invite' && <Button onClick={() => run(join)}>Scan invitation</Button>}
        {prompt && <Enrollment prompt={prompt} onClose={() => finish('Preview closed')} />}
      </article>
    </div>
    <p>Local test only. Scans read the codes on this page. Close the window to discard test data.</p>
  </main>;
}

WebAssembly.compileStreaming(fetch('/join.wasm')).then(module => {
  createRoot(document.getElementById('preview')).render(<Preview module={module} />);
});
