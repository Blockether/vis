// @vitest-environment jsdom
import { cleanup, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { SessionSidebar } from './SessionSidebar';

afterEach(cleanup);

it('paints the docked sidebar in place while the file tree loads', async () => {
  const original = HTMLElement.prototype.animate;
  const animate = vi.fn(() => ({ cancel: vi.fn() } as unknown as Animation));
  HTMLElement.prototype.animate = animate;
  try {
    const client = { suggestFiles: async () => [{ name: 'ready.ts', size: '', status: 'clean' as const, age: '' }] };
    render(<SessionSidebar client={client} sid="cold" selected="files" onSelect={vi.fn()}
      onOpen={vi.fn()} onClose={vi.fn()} files={null} review={null} processes={null} live={null} />);
    const pane = screen.getByRole('complementary', { name: 'Session sidebar' });
    expect(animate.mock.contexts).not.toContain(pane);
    expect(pane.querySelector('[data-slot="skeleton"]')).toBeVisible();
    expect(await screen.findByText('ready.ts')).toBeVisible();
    expect(pane.querySelector('[data-slot="skeleton"]')).toBeNull();
  } finally {
    HTMLElement.prototype.animate = original;
  }
});
