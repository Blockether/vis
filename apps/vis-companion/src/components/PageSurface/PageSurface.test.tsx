// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { useState } from 'react';
import { PageSurface, type Viewport } from './PageSurface';

afterEach(() => {
  cleanup();
  vi.restoreAllMocks();
  vi.unstubAllGlobals();
});

function Preview({ native }: { native: boolean }) {
  const [device, choose] = useState<Viewport>({ id: 'responsive', width: 800, height: 600, agent: 'desktop' });
  return <PageSurface enabled device={device} choose={choose} native={native} onLayout={() => {}} zoom={1}>
    {fit => <output>{fit?.scale}</output>}
  </PageSurface>;
}

it.each([false, true])('allows manual zoom beyond the fit scale and restores fit (native %s)', native => {
  vi.stubGlobal('ResizeObserver', class { observe() {} disconnect() {} });
  vi.spyOn(HTMLElement.prototype, 'clientWidth', 'get').mockReturnValue(400);
  vi.spyOn(HTMLElement.prototype, 'clientHeight', 'get').mockReturnValue(300);
  render(<Preview native={native} />);
  const scale = () => fireEvent.click(screen.getByRole('combobox', { name: 'Scale' }));
  const surface = screen.getByRole('status').parentElement!;
  expect(surface).toHaveStyle({ width: '400px', height: '300px' });
  scale();
  for (const n of [100, 125, 150, 175, 200]) expect(screen.getByRole('option', { name: n + '%' })).toBeVisible();
  fireEvent.click(screen.getByRole('option', { name: '200%' }));
  expect(screen.getByRole('status')).toHaveTextContent('2');
  expect(screen.getByLabelText('Viewport width')).toHaveValue('800');
  expect(screen.getByLabelText('Viewport height')).toHaveValue('600');
  if (native) expect(surface).toHaveClass('max-w-full', 'max-h-full');
  else {
    expect(surface).toHaveStyle({ width: '1600px', height: '1200px' });
    expect(surface.parentElement).toHaveClass('overflow-auto');
  }
  scale();
  fireEvent.click(screen.getByRole('option', { name: 'Fit to window' }));
  expect(surface).toHaveStyle({ width: '400px', height: '300px' });
});
