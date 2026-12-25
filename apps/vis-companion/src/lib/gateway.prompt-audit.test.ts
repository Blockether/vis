// @vitest-environment jsdom
import { describe, expect, it } from 'vitest';

import { mockGateway, reply } from '../test-gateway';
import { GatewayClient } from './gateway';

const client = () => new GatewayClient({ url: 'http://gateway.example.com:7890' });

/** The popup only paints what these calls return, so their routes and bodies are the whole contract. */
describe('the prompt audit routes', () => {
  it('reads the audit of a session', async () => {
    const gateway = mockGateway({ promptAudit: { root: '/p', verdicts: [], variants: [], decisions: [], open: 0, auditor: null } });
    await client().promptAudit('s1');
    expect(gateway.calls).toMatchObject([{ route: 'promptAudit', params: { sid: 's1' } }]);
  });

  it('records a decision with its verdict and note', async () => {
    const gateway = mockGateway({ promptAuditDecision: { id: 'd-1' } });
    const decision = { variant: 'py/leader/interactive', key: 'vis | Rules', verdict: 'rewrite', note: 'shorter' } as const;
    await client().promptAuditDecision('s1', decision);
    expect(gateway.calls).toMatchObject([{ route: 'promptAuditDecision', params: { sid: 's1' }, body: decision }]);
  });

  it('closes a decision on the resolve route of that id', async () => {
    const gateway = mockGateway({ promptAuditResolve: { id: 'd-1', resolved: 'done in abc' } });
    await client().promptAuditResolve('s1', 'd-1', 'done in abc');
    expect(gateway.calls).toMatchObject([
      { route: 'promptAuditResolve', params: { sid: 's1', id: 'd-1' }, body: { note: 'done in abc' } },
    ]);
  });

  it('writes the baseline and opens the auditor, each with a body', async () => {
    const gateway = mockGateway({ promptAuditAccept: { variants: ['py/leader/interactive'] }, promptAuditAuditor: {} });
    await client().promptAuditAccept('s1');
    await client().promptAuditAuditor('s1');
    expect(gateway.calls).toMatchObject([
      { route: 'promptAuditAccept', params: { sid: 's1' }, body: {} },
      { route: 'promptAuditAuditor', params: { sid: 's1' }, body: {} },
    ]);
  });

  it('sends the chosen decisions and reads the queued turn', async () => {
    const gateway = mockGateway({ promptAuditSend: reply(202, { turn_id: 't-9' }) });
    await expect(client().promptAuditSend('s1', { ids: ['d-1'] })).resolves.toEqual({ turn_id: 't-9' });
    expect(gateway.calls).toMatchObject([{ route: 'promptAuditSend', params: { sid: 's1' }, body: { ids: ['d-1'] } }]);
  });
});
