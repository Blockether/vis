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
  const data = { visualSelection: [{label: 'Play', path: 'button#play'}] };
  send(data);
  await user.click(pick);
  send(data, window);
  send({visualSelection: [{label: 'Play', path: 42}]});
  expect(screen.queryByText('Play')).toBeNull();
  send(data);
  expect(screen.getByText('Play')).toBeVisible();
  expect(prepare).not.toHaveBeenCalled();
  await user.click(bar.getByRole('button', {name: 'Add to prompt'}));
  expect(prepare).toHaveBeenCalledWith(expect.stringMatching(/Full.*"Play".*"button#play"/s), expect.stringContaining('Play'));
  send({visualControls: {...controls, active: 1}});
  expect(screen.queryByText('Play')).toBeNull();
});

it('intercepts a nested click only while picking and toggles distinct controls', () => {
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
  expect(parent.postMessage).toHaveBeenLastCalledWith({visualSelection: [
    {label: 'Play', path: 'button:nth-child(1)'},
    {label: 'Next', path: 'button:nth-child(2)'},
  ]}, '*');
  next.click();
  expect(doc.querySelectorAll('[data-vis-picked]')).toHaveLength(1);
  frame.dispatchEvent(new KeyboardEvent('keydown', {key: 'Escape'}));
  expect(parent.postMessage).toHaveBeenLastCalledWith({visualSelection: [], exitPicking: true}, '*');
  mode(false);
  expect(doc.querySelector('[data-vis-picked]')).toBeNull();
  play.click();
  expect(action).toHaveBeenCalledOnce();
});
