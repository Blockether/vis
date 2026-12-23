// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { App } from './App';
import { useAppNavigation } from './hooks/useAppNavigation';
import { personalWorkspace } from './lib/personal-workspace';

vi.mock('./hooks/useAppNavigation', () => ({
  useAppNavigation: vi.fn(() => { throw new Error('Unexpected access to paired gateways'); }),
}));

afterEach(() => {
  cleanup();
  vi.clearAllMocks();
});

const project = '11111111-2222-4333-8444-555555555555';
const session = '11111111-2222-4333-8444-555555555556';
function identity(controller = new AbortController()) {
  const page = { id: project, name: 'Personal', sessions: [], count: 0 };
  const exchange = vi.fn().mockResolvedValueOnce({
    ...page, sessions: [{ id: session, title: 'Private review' }], count: 1,
  });
  const workspace = personalWorkspace(page, { role: 'Member', signal: controller.signal, exchange });
  return { workspace, onChange: vi.fn() };
}

it('opens an authenticated workspace without starting fleet navigation and clears it on disconnect', async () => {
  const controller = new AbortController();
  const access = identity(controller);
  render(<App identity={access} />);
  fireEvent.click(await screen.findByRole('button', { name: 'New session on Personal' }));
  expect(await screen.findByText('Private review')).toBeVisible();
  expect(access.onChange).toHaveBeenCalledOnce();
  act(() => controller.abort());
  expect(await screen.findByText('Session unavailable')).toBeVisible();
  expect(screen.queryByText('Private review')).toBeNull();
  expect(useAppNavigation).not.toHaveBeenCalled();
});

it('does not fall back to paired gateways for a closed or missing login', async () => {
  const controller = new AbortController();
  const access = identity(controller);
  controller.abort();
  const view = render(<App identity={access} />);
  expect(await screen.findByText('Session unavailable')).toBeVisible();
  view.rerender(<App identity={null} />);
  expect(screen.getByText('Session unavailable')).toBeVisible();
  view.rerender(<App identity={undefined} />);
  expect(screen.getByText('Session unavailable')).toBeVisible();
  view.rerender(<App />);
  expect(screen.getByText('Session unavailable')).toBeVisible();
  expect(useAppNavigation).not.toHaveBeenCalled();
});
