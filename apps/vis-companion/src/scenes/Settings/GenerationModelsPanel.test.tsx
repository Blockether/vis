// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import type { GenerationModels } from '@/lib/wire.generated';
import { searchMachine } from './machine-settings-model';
import { GenerationModelsPanel } from './GenerationModelsPanel';
import { SettingsSection } from '@/components/SettingsSection/SettingsSection';

afterEach(cleanup);

const llama: GenerationModels['backends'][number] = { id: 'llama.cpp', available: true, media: true, devices: ['cpu', 'metal'], reason: null };
const vision = { id: 'vision', backend: 'llama.cpp', projector: true, available: true } as const;

function openPanel(generationModels: () => Promise<GenerationModels>) {
  render(<SettingsSection title="Engines" defaultOpen>
    <GenerationModelsPanel defaultOpen client={{ generationModels }} />
  </SettingsSection>);
}

it('finishes the same catalog probe when returning to Generation before it resolves', async () => {
  let finish!: (catalog: GenerationModels) => void;
  const generationModels = vi.fn()
    .mockImplementationOnce(() => new Promise<GenerationModels>((resolve) => { finish = resolve; }))
    .mockRejectedValue(new Error('Generation catalog busy'));
  const client = { generationModels };
  const view = render(<GenerationModelsPanel defaultOpen client={client} />);
  view.unmount();
  render(<GenerationModelsPanel defaultOpen client={client} />);
  finish({ backends: [llama], models: [vision] });
  expect(await screen.findByText('vision')).toBeVisible();
  expect(generationModels).toHaveBeenCalledOnce();
});

it('refreshes an empty catalog and shows detected devices and media support', async () => {
  openPanel(vi.fn().mockResolvedValueOnce({ models: [], backends: [] }).mockResolvedValue({
    backends: [llama], models: [{ ...vision, id: 'humanizer', projector: false }, vision],
  }));
  expect(await screen.findByText('No generation models found.')).toBeVisible();
  expect(screen.getByText('No generation backends detected.')).toBeVisible();
  expect(screen.queryByText('models/generation/<id>/model.gguf')).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: 'About Model files' }));
  expect(screen.getByText('models/generation/<id>/model.gguf')).toBeVisible();
  fireEvent.click(screen.getByRole('button', { name: 'Refresh' }));
  expect(await screen.findByText('humanizer')).toBeVisible();
  expect(screen.getByText('GGUF · text only')).toBeVisible();
  expect(screen.getByText('vision')).toBeVisible();
  expect(screen.getByText('GGUF with media projector')).toBeVisible();
  fireEvent.click(screen.getByRole('button', { name: 'About llama.cpp' }));
  expect(screen.getByText('Devices: cpu, metal')).toBeVisible();
});

it('keeps GGUF text available without media and explains unavailable MLX', async () => {
  openPanel(async () => ({
    backends: [
      { ...llama, media: false, devices: ['cpu'] },
      { id: 'mlx', available: false, media: false, devices: [], reason: 'Missing MLX runtime' },
    ],
    models: [vision, { id: 'apple', backend: 'mlx', projector: false, available: false }],
  }));
  expect(await screen.findByText('Ready')).toBeVisible();
  fireEvent.click(screen.getByRole('button', { name: 'About llama.cpp' }));
  expect(screen.getByText(/libmtmd/)).toBeVisible();
  expect(screen.getByText('GGUF · projector present, media unavailable')).toBeVisible();
  fireEvent.click(screen.getByRole('button', { name: 'About mlx' }));
  expect(screen.getByText('Missing MLX runtime')).toBeVisible();
  expect(screen.getByText('MLX safetensors · backend unavailable')).toBeVisible();
  fireEvent.click(screen.getByRole('button', { name: 'About Model files' }));
  expect(screen.getByText('tokenizer.json')).toBeVisible();
  expect(screen.getByText('tokenizer_config.json')).toBeVisible();
  expect(searchMachine([], 'mlx').isGenerationShown).toBe(true);
});

it('retries a failed request and explains a missing llama.cpp backend', async () => {
  openPanel(vi.fn().mockRejectedValueOnce(new Error()).mockResolvedValue({
    models: [], backends: [{ ...llama, available: false, media: false, devices: [] }],
  }));
  fireEvent.click(await screen.findByRole('button', { name: 'Retry' }));
  fireEvent.click(await screen.findByRole('button', { name: 'About llama.cpp' }));
  expect(await screen.findByText(/libllama/)).toBeVisible();
  expect(screen.queryByText(/Could not list/)).toBeNull();
});
