// @vitest-environment jsdom
import { act, render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, expect, it, vi } from 'vitest';
import { Visualization } from './Visualization';

afterEach(() => vi.unstubAllGlobals());

it('uses Vis controls outside the frame and accepts settings only from its own preview', async () => {
  vi.stubGlobal('fetch', async () => new Response('<p>Preview</p>'));
  const user = userEvent.setup();
  render(<Visualization url="blob:preview" name="Visualization" />);
  const frame = await screen.findByTitle('Visualization') as HTMLIFrameElement;
  const source = frame.contentWindow!;
  const post = vi.spyOn(source, 'postMessage');
  const controls = { variants: ['Compact', 'Full'], active: 0, groups: [
    { id: 0, label: '', fields: [
      { id: 0, type: 'toggle', label: 'Bold', value: false },
      { id: 1, type: 'select', label: 'Align', value: 'left', options: [{label:'Right', value:'right'}] },
    ] },
  ] };
  const send = (visualControls: unknown, from: Window) => act(() => {
    window.dispatchEvent(new MessageEvent('message', { source: from, data: { visualControls } }));
  });
  send(controls, window);
  send({ ...controls, groups: [null] }, source);
  expect(screen.queryByRole('radio')).toBeNull();
  send(controls, source);
  await user.click(screen.getByRole('radio', { name: 'Full' }));
  expect(post).toHaveBeenCalledWith({ visualEdit: { variant: 1 } }, '*');
  await user.click(screen.getByRole('button', { name: 'Design settings' }));
  await user.click(screen.getByRole('switch'));
  expect(post).toHaveBeenCalledWith({ visualEdit: { group: 0, field: 0, value: true } }, '*');
  await user.click(screen.getByRole('radio', { name: 'Right' }));
  expect(post).toHaveBeenCalledWith({ visualEdit: { group: 0, field: 1, value: 'right' } }, '*');
  expect(screen.queryByRole('combobox')).toBeNull();
});
