// @vitest-environment jsdom
import { afterEach, expect, it, vi } from 'vitest';
import { GatewayClient, REQUEST_TIMEOUT_MS } from './gateway';
import type { DecisionModel } from './types';

const model: DecisionModel = {
  model_ref: 'models/sample', revision: 'abc', installed: true, residency: 'ready',
  variants: { int8: { installed: true, residency: 'ready' } },
};

const json = (body: unknown) => new Response(JSON.stringify(body));

afterEach(() => { vi.unstubAllGlobals(); vi.useRealTimers(); });

it('sends the acceptance flag as JSON only for an explicitly accepted load', async () => {
  const fetcher = vi.fn((_url: string, _init: RequestInit) => Promise.resolve(json(model)));
  vi.stubGlobal('fetch', fetcher);
  const client = new GatewayClient({ url: 'http://decisions.example.com' });
  await client.loadDecisionModel('d1-omni-600M', true);
  const [url, load] = fetcher.mock.calls[0];
  expect(new URL(url).pathname).toBe('/v1/decisions/models/d1-omni-600M/load');
  expect(load.method).toBe('POST');
  expect(new Headers(load.headers).get('Content-Type')).toBe('application/json');
  expect(load.body).toBe(JSON.stringify({ accept_license: true }));
});

it('lists models, waits past the normal deadline for a bodyless load, and calls System One', async () => {
  vi.useFakeTimers();
  const answer = { model: model.model_ref, answers: { intent: { choice: 'question' } } };
  const fetcher = vi.fn((_url: string, _init: RequestInit) => Promise.resolve(json(answer)))
    .mockResolvedValueOnce(json({ models: [model] }))
    .mockImplementationOnce(() => new Promise((resolve) => {
      setTimeout(() => resolve(json(model)), REQUEST_TIMEOUT_MS + 1);
    }));
  vi.stubGlobal('fetch', fetcher);
  const client = new GatewayClient({ url: 'http://decisions.example.com', token: 'test-token' });

  await expect(client.decisionModels()).resolves.toEqual({ models: [model] });
  const loaded = expect(client.loadDecisionModel(model.model_ref)).resolves.toEqual(model);
  await vi.advanceTimersByTimeAsync(REQUEST_TIMEOUT_MS + 1);
  await loaded;
  await expect(client.testDecisionModel(model.model_ref)).resolves.toEqual(answer);

  expect(fetcher.mock.calls.map(([url, init]) => [new URL(url).pathname, init.method])).toEqual([
    ['/v1/decisions/models', 'GET'],
    ['/v1/decisions/models/models%2Fsample/load', 'POST'],
    ['/v1/systemone', 'POST'],
  ]);
  const load = fetcher.mock.calls[1][1];
  expect(load.body).toBeUndefined();
  expect(new Headers(load.headers).get('Content-Type')).toBeNull();
  expect(JSON.parse(String(fetcher.mock.calls[2][1].body))).toEqual({
    model: model.model_ref, task: 'intent', state: 'What time is it?',
  });
});
