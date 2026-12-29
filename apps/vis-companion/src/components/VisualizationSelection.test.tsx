// @vitest-environment jsdom
import { act, fireEvent, render, screen, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, expect, it, vi } from 'vitest';
import { PreviewEdits, previewEdits, VisualizationPrompt } from '../lib/visualization-prompt';
import { VISUALIZATION_SELECTION } from '../lib/visualization-selection';
import { VisualizationPreview } from './Visualization';

afterEach(() => vi.unstubAllGlobals());

it('puts expand in the toolbar and adds only explicit picks from this preview to the draft', async () => {
  vi.stubGlobal('fetch', async () => new Response('<button>Play</button>'));
  // With a mouse, the comment field takes the focus as it opens.
  vi.stubGlobal('matchMedia', (query: string) => ({ matches: query.includes('pointer: fine') }));
  const user = userEvent.setup();
  const prepare = vi.fn();
  const open = vi.fn();
  render(<VisualizationPrompt.Provider value={prepare}>
    <VisualizationPreview source="Music" url="blob:preview" failed={false} open={open} />
  </VisualizationPrompt.Provider>);
  const frame = await screen.findByTitle('Visualization') as HTMLIFrameElement;
  const source = frame.contentWindow!;
  const send = (data: unknown, from: Window = source) => act(() => {
    window.dispatchEvent(new MessageEvent('message', { source: from, data }));
  });
  const controls = { variants: ['Full', 'Small'], active: 0, groups: [] };
  send({ visualControls: controls });
  const bar = within(screen.getByRole('group', {name: 'Visualization controls'}));
  await user.click(bar.getByRole('button', {name: 'Expand visualization'}));
  expect(open).toHaveBeenCalledOnce();
  const pick = bar.getByRole('button', {name: 'Select elements'});
  const box = {left: 10, top: 20, bottom: 40};
  const data = { visualPick: {id: 1, label: 'Play', path: 'button#play', box, comment: 'untrusted'} };
  send(data);
  await user.click(pick);
  expect(screen.queryByText(/Select elements in the preview/i)).toBeNull();
  expect(bar.queryByRole('status')).toBeNull();
  send(data, window);
  send({visualPick: {...data.visualPick, path: 42}});
  expect(screen.queryByText('Play')).toBeNull();
  send(data);
  const comment = () => screen.getByRole('textbox', {name: 'Element comment'});
  expect(bar.queryByRole('status')).toBeNull();
  expect(comment()).toHaveFocus();
  expect(comment()).toHaveValue('');
  expect(comment()).toHaveAttribute('placeholder', 'Add a comment…');
  expect(comment().closest('form')).toHaveClass('diff-draft');
  const submit = screen.getByRole('button', {name: 'Comment'});
  expect(submit).toBeDisabled();
  expect(screen.queryByRole('button', {name: 'Cancel'})).toBeNull();
  expect(comment().nextElementSibling).toBe(submit);
  expect(comment()).toHaveAttribute('rows', '1');
  await user.type(comment(), 'Make smaller');
  const pause = {visualPick: {label: 'Pause', path: 'button#pause', box}};
  send(pause);
  expect(comment()).toHaveValue('Make smaller');
  const cross = screen.getByRole('button', {name: 'Unselect Pause'});
  expect(cross.querySelector('svg')).not.toHaveClass('bg-accent');
  expect(cross.querySelector('svg')).toHaveClass('group-hover/close:bg-accent', 'group-hover/close:text-accent-foreground');
  const chip = cross.parentElement!.parentElement!;
  expect(within(chip).getByText('button')).toHaveClass('type-control-caption', 'casing-heading', 'emphasis-strong', 'text-accent-ink');
  expect(chip).toHaveTextContent('(Pause)');
  expect(within(chip).getByText('Pause').parentElement).toHaveClass('type-selection-label');
  expect(cross.previousElementSibling).toHaveClass('h-(--layout-sm)');
  expect(cross).toHaveClass('mouse:w-(--layout-lg)');
  expect(bar.getByText('2').parentElement).toBe(pick.parentElement);
  expect(pick.parentElement).not.toContainElement(bar.getByRole('button', {name: 'Add to prompt'}));
  await user.click(cross);
  send(pause);
  act(() => frame.parentElement!.dispatchEvent(new Event('scroll')));
  expect(comment()).toHaveValue('Make smaller');
  expect(screen.queryByRole('button', {name: 'Remove selection'})).toBeNull();
  await user.click(submit);
  expect(screen.queryByRole('textbox')).toBeNull();
  const next = {visualPick: {id: 2, label: 'Next', path: 'button#next', box}};
  send(next);
  await user.type(comment(), 'Move right{Control>}{Enter}{/Control}');
  expect(screen.queryByRole('textbox')).toBeNull();
  send(data);
  expect(comment()).toHaveValue('Make smaller');
  await user.type(comment(), ' discarded');
  expect(screen.queryByRole('button', {name: 'Cancel'})).toBeNull();
  expect(screen.queryByRole('button', {name: 'Remove selection'})).toBeNull();
  await user.keyboard('{Escape}');
  send(data);
  expect(comment()).toHaveValue('Make smaller');
  await user.type(comment(), ' please');
  await user.click(screen.getByRole('button', {name: 'Save'}));
  const title = {visualPick: {id: 3, label: 'Title', path: 'h1', box}};
  send(title);
  expect(screen.queryByRole('button', {name: 'Remove selection'})).toBeNull();
  await user.click(screen.getByRole('dialog').parentElement!);
  expect(bar.getByText('3')).toBeVisible();
  send(title);
  await user.type(comment(), 'Smaller{Control>}{Enter}{/Control}');
  send(title);
  expect(comment()).toHaveValue('Smaller');
  const remove = screen.getByRole('button', {name: 'Unselect Title'});
  expect(remove).not.toHaveClass('border-r');
  fireEvent.pointerDown(remove, {button: 0, clientX: 0, clientY: 0});
  fireEvent.pointerUp(remove, {button: 0, clientX: 0, clientY: 0});
  expect(comment()).toBeVisible();
  await user.click(remove);
  expect(prepare).not.toHaveBeenCalled();
  await user.click(bar.getByRole('button', {name: 'Add to prompt'}));
  expect(prepare).toHaveBeenCalledWith(expect.stringMatching(/Full.*"Play".*"button#play".*"Pause".*Make smaller please.*"Next".*"button#next".*Move right/s), expect.stringContaining('Play'));
  expect(prepare.mock.calls[0][0].match(/Make smaller please/g)).toHaveLength(1);
  expect(prepare.mock.calls[0][0]).not.toContain('Title');
  send({visualControls: {...controls, active: 1}});
  expect(screen.queryByText('Play')).toBeNull();
});

it('intercepts a nested click only while picking and reopens distinct controls', () => {
  const view = render(<iframe title="Test" />);
  const frame = view.container.querySelector('iframe')!.contentWindow!;
  const doc = frame.document;
  doc.body.innerHTML = '<button aria-label="Play"><span>▶</span></button><button>Next</button>';
  const parent = { postMessage: vi.fn() };
  new Function('window', 'document', 'parent', 'Element', VISUALIZATION_SELECTION)(
    frame, doc, parent, doc.defaultView!.Element,
  );
  const mode = (visualPicking: boolean, paths: string[] = []) => {
    const event = new MessageEvent('message', {data: {visualPicking, paths}});
    Object.defineProperty(event, 'source', {value: parent});
    frame.dispatchEvent(event);
  };
  const play = doc.querySelector('span')!;
  const next = doc.querySelectorAll('button')[1];
  const action = vi.fn();
  play.addEventListener('click', action);
  doc.elementFromPoint = vi.fn(() => play);
  const tap = new MessageEvent('message', {data: {visualClick: {x: 251, y: 169}}});
  frame.dispatchEvent(tap);
  expect(action).not.toHaveBeenCalled();
  Object.defineProperty(tap, 'source', {value: parent});
  frame.dispatchEvent(tap);
  expect(doc.elementFromPoint).toHaveBeenCalledWith(251, 169);
  expect(action).toHaveBeenCalledOnce();
  action.mockClear();
  mode(true);
  frame.dispatchEvent(tap);
  next.click();
  expect(action).not.toHaveBeenCalled();
  const picks = () => parent.postMessage.mock.calls.map(([data]) => data.visualPick);
  expect(picks()).toMatchObject([
    {label: 'Play', path: 'button:nth-child(1)'},
    {label: 'Next', path: 'button:nth-child(2)'},
  ]);
  next.click();
  expect(picks()[2].path).toBe(picks()[1].path);
  expect(doc.querySelectorAll('[data-vis-picked]')).toHaveLength(2);
  const title = doc.createElement('p');
  title.textContent = 'Song';
  doc.body.append(title);
  const range = doc.createRange();
  range.getBoundingClientRect = () => new DOMRect(10, 20, 44, 16);
  vi.spyOn(doc, 'createRange').mockReturnValue(range);
  title.click();
  expect(doc.querySelectorAll<HTMLElement>('[data-vis-picked]')[2].style.width).toBe('44px');
  frame.dispatchEvent(new Event('resize'));
  expect(parent.postMessage).not.toHaveBeenCalledWith({closeVisualComment: true}, '*');
  frame.dispatchEvent(new KeyboardEvent('keydown', {key: 'Escape'}));
  expect(parent.postMessage).toHaveBeenLastCalledWith({exitPicking: true}, '*');
  mode(false);
  expect(doc.querySelector('[data-vis-picked]')).toBeNull();
  mode(false, ['missing', '[', 'button:nth-child(1)']);
  expect(doc.querySelectorAll('[data-vis-picked]')).toHaveLength(1);
  play.click();
  expect(action).toHaveBeenCalledOnce();
  doc.body.innerHTML = '<section data-variant hidden><button id="play"></button></section><section data-variant><button id="play"></button></section>';
  const visible = vi.spyOn(doc.querySelectorAll('button')[1], 'getBoundingClientRect');
  mode(false, ['button#play']);
  expect(visible).toHaveBeenCalled();
});

it('restores per-variant picks across devices without sending private text into the preview', async () => {
  const first = {variant: 0, path: 'button#play', label: 'Play', comment: 'Private note'};
  const second = {...first, variant: 1, comment: ''};
  const gateway = vi.fn().mockResolvedValueOnce({edits: [{variant: 1}, first]}).mockResolvedValue({});
  const frame = {postMessage: vi.fn()};
  const edits = previewEdits('selection-first', gateway);
  const picks = vi.fn();
  const close = edits.connect(frame as unknown as Window, picks);
  await Promise.resolve();
  expect(picks).toHaveBeenLastCalledWith([first]);
  edits.edit(second);
  edits.edit({...second, comment: 'Private revision'});
  close();
  await Promise.resolve();
  const saved = gateway.mock.lastCall![0];
  expect(saved).toEqual([{variant: 1}, first, {...second, comment: 'Private revision'}]);
  const remote = vi.fn().mockResolvedValue({edits: saved});
  const other = previewEdits('selection-second', remote);
  const detach = other.connect(frame as unknown as Window, picks);
  await Promise.resolve();
  expect(picks).toHaveBeenLastCalledWith(saved.slice(1));
  other.edit({variant: 0, path: first.path, remove: true});
  detach();
  expect(remote).toHaveBeenLastCalledWith([{variant: 1}, saved[2]]);
  expect(JSON.stringify(frame.postMessage.mock.calls)).not.toContain('Private');
});

it('reopens the saved comment only on its variant with no local cache', async () => {
  vi.stubGlobal('fetch', async () => new Response('<button>Play</button>'));
  const user = userEvent.setup();
  const prepare = vi.fn();
  const pick = {variant: 1, path: 'button#play', label: 'Play', comment: 'Use green', comment_group: 'buttons'};
  const pause = {...pick, label: 'Pause', path: 'button#pause'};
  const other = {...pick, label: 'Title', path: 'h1', comment_group: 'heading'};
  const remote = vi.fn().mockResolvedValue({edits: [{variant: 1}, pick, pause, other]});
  const key = 'selection-reopen';
  localStorage.removeItem('vis.visualization.' + key);
  const view = render(<VisualizationPrompt.Provider value={prepare}>
    <PreviewEdits.Provider value={previewEdits(key, remote)}>
      <VisualizationPreview source="Music" url="blob:preview" failed={false} open={vi.fn()} />
    </PreviewEdits.Provider>
  </VisualizationPrompt.Provider>);
  const frame = await screen.findByTitle('Visualization') as HTMLIFrameElement;
  const source = frame.contentWindow!;
  const send = async (data: unknown) => act(async () => {
    window.dispatchEvent(new MessageEvent('message', {source, data}));
  });
  const switchTo = (active: number) => send({visualControls: {variants: ['Small', 'Full'], active, groups: []}});
  await switchTo(0);
  expect(remote).toHaveBeenCalledWith();
  await user.click(screen.getByRole('button', {name: 'Add to prompt'}));
  expect(prepare.mock.calls[0][0]).toBe('visualize "Music"\nVariant 1 of 2 "Small"');
  await switchTo(1);
  await user.click(screen.getByRole('button', {name: 'Select elements'}));
  await send({visualPick: {path: pick.path, label: pick.label, box: {left: 0, top: 0, bottom: 20}}});
  expect(screen.getByRole('textbox', {name: 'Element comment'})).toHaveValue('Use green');
  expect(screen.getByRole('button', {name: 'Unselect Pause'})).toBeVisible();
  expect(screen.queryByRole('button', {name: 'Unselect Title'})).toBeNull();
  await user.click(screen.getByRole('button', {name: 'Unselect Play'}));
  expect(screen.getByRole('textbox', {name: 'Element comment'})).toHaveValue('Use green');
  await user.click(screen.getByRole('button', {name: 'Unselect Pause'}));
  expect(screen.queryByRole('textbox')).toBeNull();
  view.unmount();
  expect(remote).toHaveBeenLastCalledWith([{variant: 1}, other]);
  localStorage.removeItem('vis.visualization.' + key);
});

it('keeps a saved comment when the same element is picked during load without limiting picks across variants', async () => {
  const saved = {variant: 0, path: 'button#play', label: 'Play', comment: 'Use green'};
  const remote = vi.fn().mockResolvedValueOnce({edits: [saved]}).mockResolvedValue({});
  const edits = previewEdits('selection-loading', remote);
  const close = edits.connect({postMessage: vi.fn()} as unknown as Window);
  edits.edit({...saved, comment: ''});
  await Promise.resolve();
  await Promise.resolve();
  for (let i = 1; i <= 30; i++) edits.edit({...saved, variant: i % 2, path: `button#play${i}`});
  close();
  const snapshot = remote.mock.lastCall![0];
  expect(snapshot).toHaveLength(31);
  expect(snapshot[0]).toEqual(saved);
  localStorage.removeItem('vis.visualization.selection-loading');
});
