// @vitest-environment jsdom
import { afterEach, describe, expect, it, vi } from 'vitest';

import { GatewayClient } from './gateway';

afterEach(() => {
  vi.restoreAllMocks();
  vi.unstubAllGlobals();
});

/** A gateway that records the request and answers like the route does. */
function recording(reply: unknown = {}, status = 200) {
  const calls: { url: string; method: string; body: unknown }[] = [];
  vi.stubGlobal('fetch', async (url: string, init: RequestInit) => {
    const text = typeof init.body === 'string' ? init.body : '';
    calls.push({ url: String(url), method: init.method ?? 'GET', body: text ? JSON.parse(text) : undefined });
    return new Response(JSON.stringify(reply), { status });
  });
  return calls;
}

const client = () => new GatewayClient({ url: 'http://gateway.example.com:7890' });

/**
 * The six prompt-audit routes as the gateway mounts them. The popup only paints what these
 * calls return, so their paths and bodies are the whole contract with the backend.
 */
describe('the prompt audit routes', () => {
  it('reads the audit of a session', async () => {
    const calls = recording({ root: '/p', verdicts: [], variants: [], decisions: [], open: 0, auditor: null });
    await client().promptAudit('s1');
    expect(calls[0]).toMatchObject({
      url: 'http://gateway.example.com:7890/v1/sessions/s1/prompt-audit',
      method: 'GET',
    });
  });

  it('records a decision with its verdict and note', async () => {
    const calls = recording({ id: 'd-1' });
    await client().promptAuditDecision('s1', { variant: 'py/leader/interactive', key: 'vis | Rules', verdict: 'rewrite', note: 'shorter' });
    expect(calls[0].url).toBe('http://gateway.example.com:7890/v1/sessions/s1/prompt-audit/decisions');
    expect(calls[0].body).toEqual({ variant: 'py/leader/interactive', key: 'vis | Rules', verdict: 'rewrite', note: 'shorter' });
  });

  it('closes a decision on the resolve route of that id', async () => {
    const calls = recording({ id: 'd-1', resolved: 'done in abc' });
    await client().promptAuditResolve('s1', 'd-1', 'done in abc');
    expect(calls[0]).toMatchObject({
      url: 'http://gateway.example.com:7890/v1/sessions/s1/prompt-audit/decisions/d-1/resolve',
      method: 'POST',
      body: { note: 'done in abc' },
    });
  });

  it('writes the baseline and opens the auditor, each with a body', async () => {
    const calls = recording({ variants: ['py/leader/interactive'] });
    await client().promptAuditAccept('s1');
    await client().promptAuditAuditor('s1');
    expect(calls.map((call) => call.url)).toEqual([
      'http://gateway.example.com:7890/v1/sessions/s1/prompt-audit/accept',
      'http://gateway.example.com:7890/v1/sessions/s1/prompt-audit/auditor',
    ]);
    expect(calls.map((call) => call.body)).toEqual([{}, {}]);
  });

  it('sends the chosen decisions and reads the queued turn', async () => {
    const calls = recording({ turn_id: 't-9' }, 202);
    await expect(client().promptAuditSend('s1', { ids: ['d-1'] })).resolves.toEqual({ turn_id: 't-9' });
    expect(calls[0]).toMatchObject({
      url: 'http://gateway.example.com:7890/v1/sessions/s1/prompt-audit/send',
      body: { ids: ['d-1'] },
    });
  });
});
