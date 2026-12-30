// @vitest-environment jsdom
import { cleanup, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { App } from './App';

vi.mock('@/scenes/IdentityHome/IdentityHome', () => ({ IdentityHome: () => <p>Signed-in page</p> }));

afterEach(cleanup);

const identity = { signer: vi.fn(), attach: vi.fn() };

it('keeps the signed-in page apart from the paired fleet', async () => {
  const view = render(<App identity={identity} />);
  await screen.findByText('Signed-in page');
  view.rerender(<App identity={null} />);
  expect(view.container.textContent).toBe('Session unavailable');
  view.rerender(<App />);
  expect(view.container.textContent).toBe('Session unavailable');
});

it('never turns a paired root into the signed-in page', () => {
  const view = render(<App />);
  view.rerender(<App identity={identity} />);
  expect(view.container.textContent).toBe('Session unavailable');
});
