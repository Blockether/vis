// @vitest-environment jsdom
import { globSync, readFileSync } from 'node:fs';
import { render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { useState } from 'react';
import { expect, it, vi } from 'vitest';
import { ConversationComposerFrame } from './components/ConversationComposer';
import { Dialog, DialogContent } from './components/ui/dialog';
import { Popover, PopoverContent } from './components/ui/popover';
import { stampViewport } from './lib/host';

const read = (file: string) => readFileSync(file, 'utf8');
const sources = globSync('src/**/*.{ts,tsx}', { exclude: ['**/*.test.*', 'src/{look,prototypes,dev}/**'] })
  .map((file) => ({ file, source: read(file) }));

// The amber fill has 1.4:1 on a light page. A focus mark needs 3:1.
it('marks focus with the accent edge, never with the amber fill', () => {
  const faint = /focus[\w-]*\]?:(?:ring|outline|border)-accent(?![\w-])/;
  expect(sources.filter(({ source }) => faint.test(source)).map(({ file }) => file)).toEqual([]);
});

it('lets a phone zoom the page, and gives its form fields 16px so focus does not zoom', () => {
  expect(read('index.html')).not.toMatch(/maximum-scale|user-scalable/);
  expect(read('src/typography.css')).toMatch(/@media \(pointer: coarse\) \{\s*input[^{]*textarea[^{]*\{\s*font-size: 16px;/);
});

// User report: on a phone the search was much larger than the models under it.
it('types a search at the size of its rows on a phone', () => {
  expect(read('src/typography.css')).toMatch(/input:not\([^)]*\[data-slot='search-input'\] > input\)/);
  expect(read('src/components/ui/search-input.tsx')).toMatch(/data-slot="search-input"[\s\S]*type-field/);
});

// User report: on a phone the draft was larger than the messages and its own suggestion.
it('types the draft at the size of the messages on a phone', () => {
  const coarse = read('src/typography.css').split('@media (pointer: coarse)').slice(1).join('');
  expect(coarse).not.toContain('contenteditable');
  expect(read('src/components/ComposerResponseControls.tsx')).toMatch(/data-composer-controls[\s\S]*?type-composer-copy/);
});

// User report: on a phone the comment field of a preview was much larger than the page.
it('types a comment at the size of the messages on a phone', () => {
  const coarse = read('src/typography.css').split('@media (pointer: coarse)').slice(1).join('');
  expect(coarse).toContain('textarea:not(.diff-draft > textarea)');
  expect(coarse).toMatch(/\.diff-draft > textarea \{\s*font-size: var\(--text-body\);/);
});

// User request: the model button in the composer has no fill of its own.
it('gives the model button no background', () => {
  const button = read('src/components/ComposerResponseControls.tsx').split('\n').find((line) => line.includes('type-composer-copy'));
  expect(button).toMatch(/(?<![\w:-])bg-transparent/);
});

const IPHONE = 'Mozilla/5.0 (iPhone; CPU iPhone OS 18_5 like Mac OS X) AppleWebKit/605.1.15';
const ANDROID = 'Mozilla/5.0 (Linux; Android 15; Pixel 9) AppleWebKit/537.36';
it.each([[IPHONE, true], [ANDROID, false]])('stops the zoom on focus only on iOS: %s', (agent, isFixed) => {
  const meta = document.createElement('meta');
  meta.name = 'viewport';
  meta.content = 'width=device-width';
  document.head.append(meta);
  vi.spyOn(navigator, 'userAgent', 'get').mockReturnValue(agent);
  stampViewport();
  stampViewport();
  expect(meta.content).toBe(isFixed ? 'width=device-width, maximum-scale=1' : 'width=device-width');
  meta.remove();
  vi.restoreAllMocks();
});

it('gives stacked menu rows the same touch floor as lists and keeps compact pointer menus', () => {
  const layout = read('src/layout.css');
  const tokens = read('src/tokens.css').split('@variant pointer-fine')[0];
  expect(tokens).toContain('--vis-row-height: --spacing(11);');
  expect(layout).toContain('--layout-row: var(--vis-row-height);');
  // A mouse gets the same compact menu at every width. Adjacent touch targets cannot overlap.
  expect(read('src/tokens.css')).toMatch(/@variant pointer-fine \{[^}]*--vis-menu-row-height: --spacing\(6\);/);
  expect(tokens).toContain('--vis-menu-row-height: --spacing(8);');
  expect(layout).toContain('--layout-stacked-min: var(--vis-touch-target);');
  expect(layout).toContain('--layout-menu-row: max(var(--layout-stacked-min), var(--vis-menu-row-height));');
  expect(layout).toMatch(/@variant pointer-fine \{\s*--layout-stacked-min: 0px;/);
  expect(layout).toContain('--layout-navigation-row: var(--vis-navigation-row-height, var(--layout-row));');
  expect(layout).toContain('--layout-project-row: var(--vis-project-row-height, var(--layout-navigation-row));');
  expect(layout).toContain('--layout-project-row: var(--vis-settings-row-height, var(--layout-navigation-row));');
  expect(layout).toContain('--layout-session-row: var(--vis-session-row-height, var(--layout-navigation-row));');
});

it('gives the search row, the project options and the machine switch the reach of a finger', () => {
  const trigger = (file: string, mark: string) => read(file).split(mark)[1].slice(0, 700);
  expect(trigger('src/components/ui/search-input.tsx', 'function SearchTrigger')).toContain('cn(searchRow,');
  expect(trigger('src/layout.css', '@utility picker-height')).toContain('height: var(--layout-compact-height)');
  expect(read('src/layout.css')).toContain('--layout-compact-min: var(--vis-touch-target);');
  expect(trigger('src/components/SessionNavigator.tsx', 'label="Project list options"')).toContain('project-row-height');
  expect(trigger('src/components/SessionNavigator.tsx', 'MACHINE_TAB_CLASS =')).toContain('session-row-height');
});

// User decision: on a phone the composer and the bands above it reach both edges, without a frame.
// A wider screen gives them one frame.
it('frames the composer and its bands only from the sm width up', () => {
  const frames: Array<[string, RegExp]> = [
    ['src/screens/session/SessionFooter.tsx', /data-live-phase className="([^"]*)"/],
    ['src/components/AgentDock.tsx', /data-live-phase className=\{`([^`]*)`/],
    ['src/components/AgentDock.tsx', /className=\{mix \? "([^"]*)"/],
    ['src/components/QueuedTurnsTray.tsx', /data-chip-frame className="([^"]*)"/],
  ];
  for (const [file, mark] of frames) {
    const frame = mark.exec(read(file))?.[1].split(' ');
    expect(frame, file).toEqual(expect.arrayContaining(['border-b', 'border-edge', 'sm:border', 'sm:border-field-edge']));
    expect(frame, file).not.toContain('border');
  }
  const { container } = render(<ConversationComposerFrame />);
  const card = container.querySelector('[data-composer-card]');
  expect(card).toHaveClass('sm:border', 'sm:border-field-edge');
  expect(card).not.toHaveClass('border');
});

function Opener({ kind }: { kind: 'dialog' | 'popover' }) {
  const [open, setOpen] = useState(false);
  const body = <><button>First</button><button>Last</button></>;
  return (
    <>
      <button onClick={() => setOpen(true)}>Open</button>
      <button>Behind</button>
      {open && kind === 'dialog' && (
        <Dialog onOpenChange={setOpen}><DialogContent title="Test">{body}</DialogContent></Dialog>
      )}
      {kind === 'popover' && (
        <Popover open={open} onOpenChange={setOpen}>
          <PopoverContent size="menu" label="Test" at={null}>{body}</PopoverContent>
        </Popover>
      )}
    </>
  );
}

it.each(['dialog', 'popover'] as const)('keeps Tab inside an open %s', async (kind) => {
  vi.spyOn(HTMLElement.prototype, 'getClientRects').mockReturnValue([{}] as unknown as DOMRectList);
  render(<Opener kind={kind} />);
  await userEvent.click(screen.getByRole('button', { name: 'Open' }));
  const panel = screen.getByRole('dialog', { name: 'Test' });
  expect(panel).toHaveFocus();
  for (let step = 0; step < 5; step++) {
    await userEvent.tab();
    expect(panel).toContainElement(document.activeElement as HTMLElement);
  }
});

// Regression, user report: closing a menu asked for the phone keyboard again.
it.each([[false, 'leaves the field alone on a phone'], [true, 'returns to the field with a mouse']])(
  'after a popover closes, hardware pointer %s: %s', async (mouse) => {
    vi.stubGlobal('matchMedia', (query: string) => ({
      matches: mouse, media: query, addEventListener: () => {}, removeEventListener: () => {},
    }));
    const panel = (open: boolean) => (
      <>
        <textarea aria-label="Message" />
        <Popover open={open} onOpenChange={() => {}}>
          <PopoverContent size="menu" label="Test" at={null}><button>First</button></PopoverContent>
        </Popover>
      </>
    );
    const view = render(panel(false));
    const field = screen.getByRole('textbox', { name: 'Message' });
    field.focus();
    view.rerender(panel(true));
    expect(screen.getByRole('dialog', { name: 'Test' })).toHaveFocus();
    view.rerender(panel(false));
    expect(document.activeElement === field).toBe(mouse);
    vi.unstubAllGlobals();
  });

it('closes a popover on Escape and returns focus to its opener', async () => {
  render(<Opener kind="popover" />);
  await userEvent.click(screen.getByRole('button', { name: 'Open' }));
  await userEvent.keyboard('{Escape}');
  expect(screen.queryByRole('dialog')).toBeNull();
  expect(screen.getByRole('button', { name: 'Open' })).toHaveFocus();
});
