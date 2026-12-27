// @vitest-environment jsdom
import { afterEach, expect, it, vi } from 'vitest';
import { mockGateway } from '../test-gateway';
import { GatewayClient, REQUEST_TIMEOUT_MS } from './gateway';
import type { DecisionModel } from './wire.generated';

const model: DecisionModel = {
  model_ref: 'models/sample', revision: 'abc', installed: true, residency: 'ready',
  variants: { int8: { installed: true, residency: 'ready' } },
};

afterEach(() => { vi.useRealTimers(); });

it('sends the acceptance flag as JSON only for an explicitly accepted load', async () => {
  const gateway = mockGateway({ loadDecisionModel: model });
  const client = new GatewayClient({ url: 'http://decisions.example.com' });
  await client.loadDecisionModel('d1-omni-600M', true);
  const [load] = gateway.to('loadDecisionModel');
  expect(load?.params).toEqual({ 'model-ref': 'd1-omni-600M' });
  expect(load?.headers.get('Content-Type')).toBe('application/json');
  expect(load?.body).toEqual({ accept_license: true });
});

it('lists models, waits past the normal deadline for a bodyless load, and calls System One', async () => {
  vi.useFakeTimers();
  const answer = { model: model.model_ref, answers: { intent: { choice: 'question' } } };
  const gateway = mockGateway({
    decisionModels: { models: [model] },
    loadDecisionModel: () => new Promise((resolve) => { setTimeout(() => resolve(model), REQUEST_TIMEOUT_MS + 1); }),
    testDecisionModel: answer,
  });
  const client = new GatewayClient({ url: 'http://decisions.example.com', token: 'test-token' });

  await expect(client.decisionModels()).resolves.toEqual({ models: [model] });
  await Promise.all([
    expect(client.loadDecisionModel(model.model_ref)).resolves.toEqual(model),
    vi.advanceTimersByTimeAsync(REQUEST_TIMEOUT_MS + 1),
  ]);
  await expect(client.testDecisionModel(model.model_ref)).resolves.toEqual(answer);

  expect(gateway.calls.map((call) => call.route)).toEqual(['decisionModels', 'loadDecisionModel', 'testDecisionModel']);
  const [, load, ask] = gateway.calls;
  expect(load?.params).toEqual({ 'model-ref': 'models/sample' });
  expect(load?.body).toBeUndefined();
  expect(load?.headers.get('Content-Type')).toBeNull();
  expect(ask?.body).toEqual({ model: model.model_ref, task: 'intent', state: 'What time is it?' });
});
