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

function owner(machine = 'Studio') {
  const access = {
    machine, issue: vi.fn(async () => ({
      expiresAt: Date.now() + 30000, modules: Array<boolean>(441).fill(true),
    })), scan: vi.fn(), decide: vi.fn(),
  };
  return { access, signal: new AbortController().signal };
}

it('opens People from the owner machine and drops an open invitation on back', async () => {
  const people = owner();
  render(<App people={people} />);
  expect(await screen.findByText('Studio')).toBeVisible();
  expect(screen.queryByText('Invite person')).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: 'People' }));
  fireEvent.click(screen.getByRole('button', { name: 'Invite person' }));
  expect(screen.getByText('Creating invitation…')).toBeVisible();
  // Leaving now would allow a second request beside this one.
  expect(screen.getByRole('button', { name: 'Back to machine' })).toBeDisabled();
  expect(await screen.findByRole('img')).toBeVisible();
  fireEvent.click(screen.getByRole('button', { name: 'Back to machine' }));
  fireEvent.click(screen.getByRole('button', { name: 'People' }));
  expect(screen.getByRole('button', { name: 'Invite person' })).toBeVisible();
  expect(screen.queryByRole('img')).toBeNull();
  expect(people.access.issue).toHaveBeenCalledOnce();
  expect(people.access.decide).not.toHaveBeenCalled();
  expect(useAppNavigation).not.toHaveBeenCalled();
});

it('clears People on access or login change and closes on abort', async () => {
  const people = owner();
  const view = render(<App people={people} />);
  fireEvent.click(await screen.findByRole('button', { name: 'People' }));
  fireEvent.click(screen.getByRole('button', { name: 'Invite person' }));
  expect(await screen.findByRole('img')).toBeVisible();
  const access = owner('Laptop').access;
  view.rerender(<App people={{ ...people, access }} />);
  expect(screen.queryByRole('img')).toBeNull();
  expect(screen.getByText('Laptop')).toBeVisible();
  fireEvent.click(screen.getByRole('button', { name: 'People' }));
  const controller = new AbortController();
  view.rerender(<App people={{ access, signal: controller.signal }} />);
  fireEvent.click(screen.getByRole('button', { name: 'People' }));
  act(() => controller.abort());
  expect(screen.getByText('Session unavailable')).toBeVisible();
  expect(screen.queryByText('Invite person')).toBeNull();
  view.rerender(<App />);
  expect(useAppNavigation).not.toHaveBeenCalled();
});

it('rejects mixed logins and prevents changing from People to a workspace', async () => {
  const people = owner();
  const view = render(<App people={people} identity={identity()} />);
  expect(screen.getByText('Session unavailable')).toBeVisible();
  view.unmount();
  const machine = render(<App people={people} />);
  expect(await screen.findByText('Studio')).toBeVisible();
  machine.rerender(<App identity={identity()} />);
  expect(screen.getByText('Session unavailable')).toBeVisible();
  expect(useAppNavigation).not.toHaveBeenCalled();
});
