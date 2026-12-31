// @vitest-environment jsdom
import { act, fireEvent, render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, expect, it, vi } from 'vitest';
import { menuPosition } from '@/lib/anchored-menu';
import { isKeyboardCovering, readViewportMetrics } from '@/lib/viewport-metrics';
import appHtml from '../../../index.html?raw';
import designHtml from '../../../design.html?raw';
import { VISUALIZATION_SHELL, VISUALIZATION_SIZE } from '@/lib/visualization';
import { previewEdits, VisualizationPrompt } from '@/lib/visualization-prompt';
import { SessionEventsContext } from '@/lib/session-events';
import { Visualization, VisualizationPreview } from './Visualization';
import { VisualizationControls } from '@/components/VisualizationControls/VisualizationControls';
import { iterationAttachment } from '@/test-wire';

afterEach(() => vi.unstubAllGlobals());

// Chrome clips isolated frames at device scale when the mobile viewport
// forbids scaling, even when the frame reports the correct innerWidth.
it.each([['app', appHtml], ['design', designHtml]])('allows the %s viewport to paint the full sandbox', (_, html) => {
  const doc = new DOMParser().parseFromString(html, 'text/html');
  const viewport = doc.querySelector<HTMLMetaElement>('meta[name="viewport"]')?.content;
  expect(viewport).toContain('width=device-width');
  expect(viewport).not.toMatch(/user-scalable\s*=\s*(no|0)/i);
});

it('uses Vis controls outside the frame and accepts settings only from its own preview', async () => {
  vi.stubGlobal('fetch', async () => new Response('<p>Preview</p>'));
  const user = userEvent.setup();
  const prepare = vi.fn();
  render(<VisualizationPrompt.Provider value={prepare}>
    <Visualization url="blob:preview" name="Visualization" />
  </VisualizationPrompt.Provider>);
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
  await user.click(screen.getByRole('button', { name: 'Next variant' }));
  expect(post).toHaveBeenCalledWith({ visualEdit: { variant: 1 } }, '*');
  send({ ...controls, active: 1 }, source);
  // User request: the count follows the name, at the usual control size and clear of it.
  const chooser = screen.getByRole('button', { name: 'Choose variant' });
  // User report: the arrows moved with the length of the name, so quick clicks missed them.
  expect([...chooser.querySelectorAll('[data-reserve]')].map(node => node.getAttribute('data-reserve')))
    .toEqual(['Compact', 'Full']);
  expect(chooser).toHaveTextContent(/^Full\s*2 \/ 2$/);
  expect(chooser).toHaveClass('type-ui');
  expect(chooser).not.toHaveClass('type-media-caption');
  // On a phone a long name gets shorter instead of pushing the arrows under the other icons.
  expect(chooser).toHaveClass('min-w-0', 'shrink');
  expect(chooser).not.toHaveClass('shrink-0');
  await user.click(chooser);
  const current = screen.getByRole('menuitemradio', { name: 'Full', checked: true });
  expect(current.querySelector('svg')).toBeNull();
  expect(screen.getByRole('menu', { name: 'Choose variant' })).toHaveClass('bg-menu', 'border', 'border-edge', 'rounded-none');
  expect(current).toHaveClass('aria-checked:bg-accent', 'aria-checked:text-accent-foreground', 'min-h-(--layout-menu-row)', 'px-(--layout-menu-inset)');
  expect(screen.getByRole('button', { name: 'Choose variant' })).toHaveClass('p-0', 'rhythm-icon');
  await user.click(screen.getByText('Compact'));
  expect(post).toHaveBeenLastCalledWith({ visualEdit: { variant: 0 } }, '*');
  await user.click(screen.getByRole('button', { name: 'Design settings' }));
  expect(screen.getByRole('button', { name: 'Design settings' }).className).toContain('text-accent-ink');
  expect(screen.queryByText('Design settings')).toBeNull();
  expect(screen.getByRole('button', { name: 'Reset' })).toBeVisible();
  expect(screen.getByRole('switch')).toHaveClass('switch-track', 'switch-small');
  await user.click(screen.getByRole('switch'));
  expect(post).toHaveBeenCalledWith({ visualEdit: { group: 0, field: 0, value: true } }, '*');
  const align = screen.getByRole('combobox', { name: 'Align' });
  expect(align).toHaveTextContent('left');
  await user.click(align);
  await user.click(screen.getByRole('option', { name: 'Right' }));
  expect(post).toHaveBeenCalledWith({ visualEdit: { group: 0, field: 1, value: 'right' } }, '*');
  expect(prepare).not.toHaveBeenCalled();
  send({ ...controls, active: 1, groups: [{id: 0, label: 'Player', fields: [
    {id: 0, type: 'range', label: 'Size', value: 31, min: 12, max: 36, step: 1, unit: 'px'},
    {id: 1, type: 'color', label: 'Ink', value: '#ff0011'},
  ]}] }, source);
  await user.click(screen.getByRole('button', { name: 'Add to prompt' }));
  expect(prepare).toHaveBeenCalledWith(expect.stringMatching(/Full.*Player.*31px.*#ff0011/s), 'Full');
  expect(screen.queryByRole('button', { name: 'Ink' })).toBeNull();
  expect(screen.getByRole('group', { name: 'Ink' })).toContainElement(screen.getByRole('slider', { name: 'Colour spectrum' }));
  const hex = screen.getByLabelText('Hex colour');
  await user.clear(hex);
  await user.type(hex, '#12345');
  const update = { visualEdit: { group: 0, field: 1, value: '#123456' } };
  expect(post).not.toHaveBeenCalledWith(update, '*');
  await user.type(hex, '6');
  expect(post).toHaveBeenCalledWith(update, '*');
});

// User report: quick clicks on the arrow were lost while the frame still answered the first one.
it('lets a preview bring its own font and nothing from the network', () => {
  const policy = /Content-Security-Policy" content="([^"]+)/.exec(VISUALIZATION_SHELL)?.[1].split('; ');
  expect(policy).toContain("default-src 'none'");
  expect(policy).toContain('font-src data:');
});

// User report: a list of choices was a row of buttons that grew wider than the panel.
it('gives the settings bold names, one text size and a dropdown that stays in its row', () => {
  const options = ['light', 'dark'].map(value => ({ value, label: value }));
  const view = { variants: ['One'], active: 0, groups: [{ id: 0, label: '', fields: [
    { id: 0, type: 'select', label: 'Theme', value: 'dark', options },
    { id: 1, type: 'range', label: 'Size', value: 24, min: 12, max: 36, step: 1, unit: 'px' },
  ] }] };
  render(<VisualizationControls view={view as never} edit={vi.fn()} picking={false} picks={[]} togglePicking={vi.fn()} />);
  fireEvent.click(screen.getByRole('button', { name: 'Design settings' }));
  expect(screen.getByText('Theme')).toHaveClass('emphasis-heading', 'type-ui');
  const theme = screen.getByRole('combobox', { name: 'Theme' });
  expect(theme).toHaveTextContent('dark');
  expect(theme).toHaveClass('max-w-3/5');
  expect(theme.parentElement).not.toHaveClass('flex-wrap');
  expect(screen.queryByRole('radio')).toBeNull();
  expect(screen.getByText('24px')).toHaveClass('type-ui');
});

it('counts every quick click before the frame answers', () => {
  const edit = vi.fn();
  const bar = (active: number) => <VisualizationControls view={{variants: ['A', 'B', 'C', 'D'], active, groups: []}}
    edit={edit} picking={false} picks={[]} togglePicking={vi.fn()} />;
  const view = render(bar(0));
  // No settings in this variant: the place of the icon stays, so the arrows do not move.
  expect(view.container.querySelectorAll('[data-icon-place]')).toHaveLength(1);
  const next = screen.getByRole('button', {name: 'Next variant'});
  fireEvent.click(next);
  fireEvent.click(next);
  view.rerender(bar(1));
  fireEvent.click(next);
  expect(edit.mock.calls.map(([change]) => change.variant)).toEqual([1, 2, 3]);
  view.rerender(bar(3));
  view.rerender(bar(1));
  fireEvent.click(next);
  expect(edit).toHaveBeenLastCalledWith({variant: 2});
});

// User report: the arrows were larger than elsewhere in the app, and full screen had another bar.
it('draws the bar at one icon size and leaves full screen from the place that opened it', () => {
  const close = vi.fn();
  const bar = {view: {variants: ['A', 'B'], active: 0, groups: []}, edit: vi.fn(), prepare: vi.fn(),
    picking: false, picks: [], togglePicking: vi.fn()};
  const {container, rerender} = render(<VisualizationControls {...bar} expand={vi.fn()} />);
  const glyphs = () => [...container.querySelectorAll('button svg')];
  const count = glyphs().length;
  // The plain view box of Lucide, as in every other chevron.
  const width = (name: string) => Number(screen.getByRole('button', {name}).querySelector('svg')!.getAttribute('viewBox')!.split(' ')[2]);
  expect(width('Next variant')).toBe(24);
  expect(width('Previous variant')).toBe(24);
  rerender(<VisualizationControls {...bar} collapse={close} />);
  expect(glyphs()).toHaveLength(count);
  fireEvent.click(screen.getByRole('button', {name: 'Exit full screen'}));
  expect(close).toHaveBeenCalledOnce();
});

// User report: the preview changed its height with each variant.
it('keeps the height of the tallest variant while switching', () => {
  const doc = document.implementation.createHTMLDocument();
  doc.body.innerHTML = '<section data-variant="A"></section><section data-variant="B" hidden></section><section data-variant="C" hidden></section>';
  const sections = [...doc.querySelectorAll('section')];
  const heights = new Map(sections.map((section, index) => [section, [100, 300, 200][index]]));
  const shown = () => sections.filter(section => section.isConnected && !section.hidden).reduce((sum, section) => sum + heights.get(section)!, 0);
  sections.forEach(section => {
    section.getBoundingClientRect = () => new DOMRect(0, 0, 400, section.hidden ? 0 : heights.get(section)!);
  });
  doc.body.getBoundingClientRect = () => new DOMRect(0, 0, 400, 20 + shown());
  let resized = () => {};
  const observer = class { constructor(callback: () => void) { resized = callback; } observe() {} };
  const parent = {postMessage: vi.fn()};
  new Function('document', 'parent', 'ResizeObserver', VISUALIZATION_SIZE)(doc, parent, observer);
  const show = (active: number) => {
    sections.forEach((section, index) => { section.hidden = index !== active; });
    resized();
    expect(sections.map(section => section.hidden)).toEqual(sections.map((_, index) => index !== active));
  };
  [0, 1, 2].forEach(show);
  expect(parent.postMessage.mock.calls.map(([message]) => message.visualHeight)).toEqual([320, 320, 320]);
  // A script can draw a variant only when it is visible. Keep that height after the switch.
  heights.set(sections[2], 500);
  resized();
  heights.set(sections[2], 200);
  show(0);
  expect(parent.postMessage).toHaveBeenLastCalledWith({visualHeight: 520}, '*');
  // A page without variants reports its own height.
  doc.body.replaceChildren();
  resized();
  expect(parent.postMessage).toHaveBeenLastCalledWith({visualHeight: 20}, '*');
});

it('replays the latest settings in an expanded preview and stops updating closed frames', () => {
  const edits = previewEdits();
  const inline = {postMessage: vi.fn()};
  const expanded = {postMessage: vi.fn()};
  edits.connect(inline as unknown as Window);
  edits.edit({variant: 1});
  edits.edit({group: 0, field: 0, value: 22});
  edits.edit({group: 0, field: 0, value: 35});
  const close = edits.connect(expanded as unknown as Window);
  expect(expanded.postMessage.mock.calls).toEqual([
    [{visualEdit: {variant: 1}}, '*'],
    [{visualEdit: {group: 0, field: 0, value: 35}}, '*'],
  ]);
  close();
  edits.edit({group: 0, reset: true});
  expect(expanded.postMessage).toHaveBeenCalledTimes(2);
  expect(inline.postMessage).toHaveBeenLastCalledWith({visualEdit: {group: 0, reset: true}}, '*');
  expanded.postMessage.mockClear();
  edits.connect(expanded as unknown as Window);
  expect(expanded.postMessage).toHaveBeenCalledTimes(1);
});

it('restores a revision after closing every frame, including hidden groups and resets', () => {
  const key = 'session:iteration:0';
  const frame = {postMessage: vi.fn()};
  const first = previewEdits(key);
  const close = first.connect(frame as unknown as Window);
  first.edit({group: 0, field: 0, value: '#cc2233'});
  first.edit({variant: 1});
  first.edit({group: 1, field: 0, value: 35});
  first.edit({group: 1, field: 1, value: false});
  close();
  frame.postMessage.mockClear();
  previewEdits('session:iteration:1').connect(frame as unknown as Window)();
  previewEdits('other:iteration:0').connect(frame as unknown as Window)();
  expect(frame.postMessage).not.toHaveBeenCalled();
  const reopened = previewEdits(key);
  const detach = reopened.connect(frame as unknown as Window);
  expect(frame.postMessage.mock.calls.map(([message]) => message.visualEdit)).toEqual([
    {group: 0, field: 0, value: '#cc2233'}, {variant: 1},
    {group: 1, field: 0, value: 35}, {group: 1, field: 1, value: false},
  ]);
  reopened.edit({group: 1, reset: true});
  detach();
  frame.postMessage.mockClear();
  previewEdits(key).connect(frame as unknown as Window)();
  expect(frame.postMessage).toHaveBeenCalledTimes(2);
});

it('keeps controls live when the browser refuses storage', () => {
  const blocked = () => { throw new Error('Storage disabled'); };
  vi.stubGlobal('localStorage', { getItem: blocked, setItem: blocked, removeItem: blocked });
  const edits = previewEdits('blocked');
  const frame = {postMessage: vi.fn()};
  const close = edits.connect(frame as unknown as Window);
  edits.edit({group: 0, field: 0, value: 30});
  edits.edit({group: 0, reset: true});
  expect(frame.postMessage).toHaveBeenCalledTimes(2);
  close();
});

it('merges edits made during the gateway read and serializes saves across devices', async () => {
  const remote = vi.fn().mockResolvedValueOnce({edits: [{variant: 0}, {group: 0, field: 1, value: 35}]})
    .mockResolvedValue({});
  const frame = {postMessage: vi.fn()};
  const edits = previewEdits('remote', remote);
  const close = edits.connect(frame as unknown as Window);
  edits.edit({variant: 1});
  await Promise.resolve();
  expect(remote).toHaveBeenLastCalledWith([{variant: 1}, {group: 0, field: 1, value: 35}]);
  edits.edit({group: 0, field: 1, value: 29});
  expect(remote).toHaveBeenCalledTimes(2);
  await Promise.resolve();
  expect(remote).toHaveBeenLastCalledWith([{variant: 1}, {group: 0, field: 1, value: 29}]);
  close();
  await Promise.resolve();
  const next = previewEdits('other-device', async () => ({edits: remote.mock.lastCall![0]}));
  const other = {postMessage: vi.fn()};
  const disconnect = next.connect(other as unknown as Window);
  await Promise.resolve();
  expect(other.postMessage).toHaveBeenCalledWith({visualEdit: {group: 0, field: 1, value: 29}}, '*');
  disconnect();
});

it('can retry a failed visualization without reloading the session', async () => {
  const { AttachmentRail } = await import('@/scenes/ChatContent/ChatContent');
  const attachmentUrl = vi.fn().mockRejectedValueOnce(new Error('offline')).mockResolvedValue('blob:retry');
  const client = {attachmentUrl, retainAttachment: () => () => {}} as unknown as import('@/lib/gateway').GatewayClient;
  vi.stubGlobal('fetch', async () => new Response('<p>Recovered</p>'));
  const attachment = iterationAttachment({filename: 'panel.visualize.html', media_type: 'text/html', iteration_id: 'step'});
  render(<AttachmentRail client={client} sid="s" attachments={[attachment]} />);
  await userEvent.setup().click(await screen.findByRole('button', {name: 'Retry visualization'}));
  expect(await screen.findByTitle('Visualization')).toHaveAttribute('srcdoc', expect.stringContaining('Recovered'));
  expect(attachmentUrl).toHaveBeenCalledTimes(2);
});

it('retries a failed preview on reconnect, not on the initial connection snapshot', () => {
  const retry = vi.fn();
  const off = vi.fn();
  let notify!: (live: boolean) => void;
  const hub = {
    subscribeConnection(callback: typeof notify) {
      notify = callback;
      callback(true);
      return off;
    },
  } as unknown as import('@/lib/subscriptions').SessionSubscriptionHub;
  const view = render(
    <SessionEventsContext.Provider value={hub}>
      <VisualizationPreview source="chart" failed url={null} open={vi.fn()} retry={retry} />
    </SessionEventsContext.Provider>,
  );
  expect(retry).not.toHaveBeenCalled();
  notify(false);
  notify(true);
  expect(retry).toHaveBeenCalledOnce();
  view.unmount();
  expect(off).toHaveBeenCalledOnce();
});

it.each([false, true])('fills a 2x sandbox without doubling the space reserved for the preview (expanded %s)', async (fill) => {
  vi.stubGlobal('devicePixelRatio', 2);
  vi.stubGlobal('fetch', async () => new Response('<p>Panel</p>'));
  render(<Visualization url="blob:panel" name="Panel" fill={fill} />);
  const frame = await screen.findByTitle('Panel') as HTMLIFrameElement;
  const send = (source: Window | null, data: object) => act(() => {
    window.dispatchEvent(new MessageEvent('message', {source, data}));
  });
  send(frame.contentWindow, {visualHeight: 408, previewWidth: 150});
  expect(frame.style.width).toBe('');
  const probe = document.querySelector<HTMLIFrameElement>('iframe[aria-hidden="true"]');
  expect(probe).not.toBeNull();
  send(probe!.contentWindow, {previewWidth: 300});
  expect(frame.style.width).toBe('');
  send(probe!.contentWindow, {previewWidth: 150});
  expect(frame).toHaveAttribute('data-scaled-visualization');
  expect(frame.style.width).toBe('200%');
  expect(frame.style.height).toBe('200%');
  expect(frame.style.clipPath).toBe('inset(0px 50% 50% 0px)');
  expect(frame.parentElement!.style.height).toBe('408px');
  // User report: full screen placed the preview elsewhere than the chat does.
  expect(frame.parentElement).not.toHaveClass('my-auto');
  const post = vi.spyOn(frame.contentWindow!, 'postMessage');
  vi.spyOn(frame, 'getBoundingClientRect').mockReturnValue(new DOMRect(15, 55, 690, 816));
  frame.dispatchEvent(new MouseEvent('click', {clientX: 266, clientY: 224, bubbles: true}));
  expect(post).toHaveBeenCalledWith({visualClick: {x: 251, y: 169}}, '*');
  expect(screen.getByTitle('Panel')).toBe(frame);
  send(frame.contentWindow, {visualHeight: 305});
  expect(frame.parentElement!.style.height).toBe('305px');
  expect(frame.parentElement!.classList.contains('max-h-[75dvh]')).toBe(!fill);
  vi.stubGlobal('devicePixelRatio', 1);
  act(() => window.dispatchEvent(new Event('resize')));
  expect(frame.style.width).toBe('');
});

it('keeps the editor inside the phone when the sandbox expands the document', () => {
  vi.stubGlobal('innerWidth', 1500);
  vi.stubGlobal('innerHeight', 2668);
  vi.stubGlobal('visualViewport', {width: 375, height: 667});
  const root = document.documentElement;
  const width = vi.spyOn(root, 'clientWidth', 'get').mockReturnValue(375);
  const height = vi.spyOn(root, 'clientHeight', 'get').mockReturnValue(667);
  try {
    render(<iframe data-scaled-visualization title="Preview" />);
    expect(isKeyboardCovering(readViewportMetrics())).toBe(false);
    expect(menuPosition({top: 206, bottom: 256, right: 513}, 320, undefined, 34))
      .toEqual({left: 43, top: 262});
    vi.stubGlobal('visualViewport', {width: 375, height: 367});
    expect(isKeyboardCovering(readViewportMetrics())).toBe(true);
  } finally {
    width.mockRestore();
    height.mockRestore();
  }
});

// User report: the message box jumped, because a press on the bar took its focus and closed the keyboard.
it('keeps the keyboard up when a button of the preview bar is pressed', () => {
  render(<VisualizationControls view={{ variants: ['One', 'Two'], active: 0, groups: [] }} edit={() => {}} expand={() => {}}
    prepare={() => {}} picking={false} picks={[]} togglePicking={() => {}} />);
  expect(screen.getByRole('button', { name: 'Select elements' })).toBeInTheDocument();
  // `false` says that the press was cancelled, so focus stays in the message box.
  for (const button of screen.getAllByRole('button')) expect(fireEvent.mouseDown(button)).toBe(false);
});
