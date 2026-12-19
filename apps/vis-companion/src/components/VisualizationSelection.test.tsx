// @vitest-environment jsdom
import { act, render, screen, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, expect, it, vi } from 'vitest';
import { VisualizationPrompt } from '../lib/visualization-prompt';
import { VISUALIZATION_SELECTION } from '../lib/visualization-selection';
import { VisualizationPreview } from './Visualization';

afterEach(() => vi.unstubAllGlobals());

it('puts expand in the toolbar and adds only explicit picks from this preview to the draft', async () => {
  vi.stubGlobal('fetch', async () => new Response('<button>Play</button>'));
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
  expect(comment().previousElementSibling).toBe(screen.getByRole('button', {name: 'Cancel'}));
  expect(comment().nextElementSibling).toBe(submit);
  expect(comment()).toHaveAttribute('rows', '1');
  await user.type(comment(), 'Make smaller');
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
  await user.click(screen.getByRole('button', {name: 'Cancel'}));
  send(data);
  expect(comment()).toHaveValue('Make smaller');
  await user.type(comment(), ' please');
  await user.click(screen.getByRole('button', {name: 'Save'}));
  const title = {visualPick: {id: 3, label: 'Title', path: 'h1', box}};
  send(title);
  expect(screen.queryByRole('button', {name: 'Remove selection'})).toBeNull();
  await user.click(screen.getByRole('button', {name: 'Cancel'}));
  expect(bar.getByText('2')).toBeVisible();
  send(title);
  await user.type(comment(), 'Smaller{Control>}{Enter}{/Control}');
  send(title);
  expect(comment()).toHaveValue('Smaller');
  await user.click(screen.getByRole('button', {name: 'Remove selection'}));
  expect(prepare).not.toHaveBeenCalled();
  await user.click(bar.getByRole('button', {name: 'Add to prompt'}));
  expect(prepare).toHaveBeenCalledWith(expect.stringMatching(/Full.*"Play".*"button#play".*Make smaller please.*"Next".*"button#next".*Move right/s), expect.stringContaining('Play'));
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
  const mode = (visualPicking: boolean) => {
    const event = new MessageEvent('message', {data: {visualPicking}});
    Object.defineProperty(event, 'source', {value: parent});
    frame.dispatchEvent(event);
  };
  const play = doc.querySelector('span')!;
  const next = doc.querySelectorAll('button')[1];
  const action = vi.fn();
  play.addEventListener('click', action);
  mode(true);
  play.click();
  next.click();
  expect(action).not.toHaveBeenCalled();
  const picks = () => parent.postMessage.mock.calls.map(([data]) => data.visualPick);
  expect(picks()).toMatchObject([
    {label: 'Play', path: 'button:nth-child(1)'},
    {label: 'Next', path: 'button:nth-child(2)'},
  ]);
  next.click();
  expect(picks()[2].id).toBe(picks()[1].id);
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
  play.click();
  expect(action).toHaveBeenCalledOnce();
});
