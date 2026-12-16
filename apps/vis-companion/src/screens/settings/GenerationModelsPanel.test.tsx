// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { GenerationModelsPanel } from './GenerationModelsPanel';
import { SettingsSection } from './SettingsLayout';

afterEach(cleanup);

it('refreshes the local GGUF catalog and identifies media projectors', async () => {
  const generationModels = vi.fn().mockResolvedValueOnce({ models: [] }).mockResolvedValue({ models: [
    { id: 'humanizer', projector: false }, { id: 'vision', projector: true },
  ] });
  render(<SettingsSection title="Engines" defaultOpen>
    <GenerationModelsPanel client={{ generationModels }} />
  </SettingsSection>);
  fireEvent.click(screen.getByRole('button', { name: 'Show Generation models' }));
  expect(await screen.findByText('models/generation/<id>/model.gguf')).toBeVisible();
  fireEvent.click(screen.getByRole('button', { name: 'Refresh' }));
  expect(await screen.findByText('humanizer')).toBeVisible();
  expect(screen.getByText('GGUF · text only')).toBeVisible();
  expect(screen.getByText('vision')).toBeVisible();
  expect(screen.getByText('GGUF with media projector')).toBeVisible();
});
