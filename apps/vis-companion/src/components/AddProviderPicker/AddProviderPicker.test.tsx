// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';
import type { ProviderPreset } from '@/lib/wire.generated';
import { AddProviderBand, AddProviderPicker } from '@/components/AddProviderPicker/AddProviderPicker';
import { type ProviderAuth } from '@/lib/provider-auth';

afterEach(cleanup);

const preset = (id: string): ProviderPreset => ({
  id,
  label: id.toUpperCase(),
  auth_kind: 'oauth',
  is_local: false,
  models: [],
  base_url: 'https://example.com/v1',
});

/**
 * Only the fields the band reads: what the gateway said is addable, what is in
 * flight, and the calls a pick makes. A static render of it runs no effect and no
 * handler, which is exactly what the first two cases ask — what the FIRST paint
 * of this panel puts on screen for a machine with nothing left to add.
 */
const auth = (presets: ProviderPreset[] | null): ProviderAuth =>
  ({
    presets,
    pending: null,
    loadPresets: async () => {},
    addProvider: async () => {},
  }) as unknown as ProviderAuth;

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

// Reported over a screenshot of the settings dialog: the picker was a sheet
// standing on the very dialog it had been opened from. It is a band of the
// Providers panel now — opened and closed by the one verb, with no dialog of its
// own, and a local runtime asks for its address in that same band.
describe('AddProviderPicker', () => {
  it('keeps custom providers available after all presets are configured', () => {
    render(<AddProviderBand auth={state({ presets: [] })} />);
    expect(screen.getByRole('button', { name: 'Add a provider' })).toHaveTextContent('More providers');
  });

  it('adds a preset on the spot and closes the band behind it', async () => {
    const added: string[] = [];
    const state = {
      ...auth([preset('mistral')]),
      addProvider: async (chosen: ProviderPreset) => {
        added.push(chosen.id);
      },
    } as unknown as ProviderAuth;
    render(<AddProviderBand auth={state} />);
    fireEvent.click(screen.getByRole('button', { name: 'Add a provider' }));
    fireEvent.click(screen.getByText('MISTRAL'));

    await waitFor(() => expect(added).toEqual(['mistral']));
    await waitFor(() => expect(screen.queryByText('MISTRAL')).toBeNull());
  });
});

it('accepts custom models when no presets remain', async () => {
  const addProvider = vi.fn(async () => {});
  render(<AddProviderPicker auth={state({ presets: [], addProvider })} onClose={() => {}} />);
  fireEvent.click(screen.getByText('Custom provider'));
  const enter = (placeholder: string, value: string) =>
    fireEvent.change(screen.getByPlaceholderText(placeholder), { target: { value } });
  enter('my-provider', 'local-test');
  enter('org/model, another-model', 'org/model, alpha, alpha');
  enter('http://localhost:1234/v1', 'https://example.org/v1');
  fireEvent.click(screen.getByText('OpenAI Chat Completions'));
  fireEvent.click(await screen.findByText('Anthropic Messages'));
  fireEvent.click(screen.getByText('Add custom provider'));
  expect(addProvider).toHaveBeenCalledWith(
    { id: 'local-test', label: 'local-test', auth_kind: 'api-key' },
    'https://example.org/v1',
    { api_style: 'anthropic', models: ['org/model', 'alpha'] },
  );
});
