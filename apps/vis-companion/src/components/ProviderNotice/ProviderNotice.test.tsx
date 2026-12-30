// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { renderToStaticMarkup } from 'react-dom/server';
import { afterEach, describe, expect, it, vi } from 'vitest';
import type { AuthFlow } from '@/lib/types';
import type { RouterProvider } from '@/lib/wire.generated';
import { routerProvider } from '@/test-wire';
import { ProviderNotice } from '@/components/ProviderNotice/ProviderNotice';
import { type ProviderAuth } from '@/lib/provider-auth';

afterEach(cleanup);

const provider = (id: string): RouterProvider =>
  routerProvider({ id, label: id.toUpperCase(), models: ['m1'] });

/** The fields a notice reads: the two banners and the flow, nothing else. */
const state = (fields: Partial<ProviderAuth>): ProviderAuth =>
  ({
    err: null,
    note: null,
    flow: null,
    pending: null,
    apiKey: '',
    fieldValues: {},
    redirectUrl: '',
    setApiKey: () => {},
    setFieldValue: () => {},
    setRedirectUrl: () => {},
    finishApiKey: async () => {},
    finishPkce: async () => {},
    cancelFlow: async () => {},
    sameAccount: null,
    answerSameAccount: async () => {},
    openSignInPage: () => {},
    ...fields,
  }) as unknown as ProviderAuth;

const apiKeyFlow = (providerId: string): AuthFlow => ({
  flow_id: 'f1',
  provider_id: providerId,
  kind: 'api-key',
  expires_at: Date.now() + 3_600_000,
  instructions: ['Z.ai (Coding Plan) requires a static API key.'],
});

// Reported: the Providers screen painted "Z.ai (Coding Plan): signed out." and
// the whole "Finish sign-in" API-key form ABOVE the provider list, so a status
// and a key prompt belonging to one provider floated outside every provider.
describe('ProviderNotice', () => {
  it('paints the running sign-in inside the provider the flow belongs to', () => {
    const html = renderToStaticMarkup(
      <ProviderNotice
        auth={state({ flow: apiKeyFlow('zai-coding-plan') })}
        provider={provider('zai-coding-plan')}
      />,
    );
    expect(html).toContain('Finish sign-in');
    expect(html).toContain('API key');
  });

  it('asks for the extra fields of an api-key flow and keeps each value by id', () => {
    const typed: [string, string][] = [];
    render(
      <ProviderNotice
        auth={state({
          flow: {
            ...apiKeyFlow('alibaba-coding-plan'),
            instructions: ['Enter the API key.', 'Optional: an AccessKey pair reads the quota.'],
            fields: [
              { id: 'access_key_id', label: 'AccessKey ID', secret: false, optional: true },
              { id: 'access_key_secret', label: 'AccessKey Secret', secret: true, optional: true },
            ],
          },
          setFieldValue: (id: string, value: string) => typed.push([id, value]),
        })}
        provider={provider('alibaba-coding-plan')}
      />,
    );
    expect(screen.getByLabelText('AccessKey Secret (optional)').getAttribute('type')).toBe('password');
    expect(screen.getByText('Optional: an AccessKey pair reads the quota.')).toBeTruthy();
    fireEvent.change(screen.getByLabelText('AccessKey ID (optional)'), {
      target: { value: 'LTAI-test' },
    });
    expect(typed).toEqual([['access_key_id', 'LTAI-test']]);
  });

  it('says nothing in the other providers while one of them is signing in', () => {
    const html = renderToStaticMarkup(
      <ProviderNotice
        auth={state({ flow: apiKeyFlow('zai-coding-plan') })}
        provider={provider('anthropic')}
      />,
    );
    expect(html).toBe('');
  });
});

it('saves a long masked key only on confirmation', () => {
  const finishApiKey = vi.fn(async () => {});
  const apiKey = 'example-'.repeat(5);
  render(<ProviderNotice auth={state({ flow: apiKeyFlow('my-gateway'), apiKey, finishApiKey })} provider={provider('my-gateway')} />);
  const key = screen.getByLabelText('API key');
  expect(key).toHaveValue(apiKey);
  fireEvent.focus(key);
  fireEvent.blur(key);
  expect(finishApiKey).not.toHaveBeenCalled();
  const save = screen.getByRole('button', { name: 'Save key' });
  expect(save).not.toHaveClass('flex-1');
  fireEvent.click(save);
  expect(finishApiKey).toHaveBeenCalledOnce();
});

it('reveals only the current key and masks it again when focus leaves', () => {
  const finishApiKey = vi.fn(async () => {});
  render(<ProviderNotice auth={state({ flow: apiKeyFlow('my-gateway'), apiKey: 'example', finishApiKey })} provider={provider('my-gateway')} />);
  const key = screen.getByLabelText('API key');
  const eye = screen.getByRole('button', { name: 'Show value' });
  fireEvent.click(eye);
  expect(key).toHaveAttribute('type', 'text');
  expect(key).toHaveValue('example');
  fireEvent.click(screen.getByRole('button', { name: 'Hide value' }));
  expect(key).toHaveAttribute('type', 'password');
  fireEvent.click(eye);
  fireEvent.blur(eye, { relatedTarget: screen.getByText('Save key') });
  expect(key).toHaveAttribute('type', 'password');
  expect(finishApiKey).not.toHaveBeenCalled();
});
