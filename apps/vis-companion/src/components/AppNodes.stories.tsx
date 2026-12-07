import type { Meta, StoryObj } from '@storybook/react-vite';
import { useState } from 'react';
import { expect, fn, userEvent, waitFor, within } from 'storybook/test';

import { liveViewFromWire, type LiveView } from '../lib/live-view';
import { LiveViewPanel } from './LiveView';
import { REVIEW_PATCH } from '../dev/review-patch';
import { sameAnchor } from '../lib/app-diff';
import { DiffNodeView, type AppNodeActions } from './AppNodes';
import { ChevronIcon } from './icons';
import { BandButton, BandSlotContext, PaneHeader } from './ui';
import type { LiveDiffNode } from '../lib/live-view';

/**
 * An app attachment for code review (issue #421): a diff with a thread on a line,
 * and a saved draft that the next message of the session adds. The widths are the phone widths of the
 * issue and a desktop width.
 */
function review(): LiveView {
  const view = liveViewFromWire({
    id: 'app-review',
    title: 'Code review',
    placement: 'attachment',
    seq: 3,
    nodes: [
      {
        id: 'review',
        type: 'diff',
        label: 'Review',
        old_revision: '4537230',
        new_revision: '9f1c2ab',
        patch: [
          'diff --git a/src/app/view/core.rs b/src/app/view/core.rs',
          '--- a/src/app/view/core.rs',
          '+++ b/src/app/view/core.rs',
          '@@ -10,4 +10,5 @@ mod live',
          ' fn open_live(session_id: &str, view: View) { record_view(session_id, normalize_live_view(view)) }',
          '-fn close_live(id: Id) { sink::close(id) }',
          '+fn close_live(id: Id, reason: Reason) { sink::close(id, Close { reason, at: SystemTime::now() }) }',
          '+fn archive_live(id: Id) { sink::archive(id) }',
          ' fn live_events(id: Id) -> Vec<Event> { events(id).items() }',
        ].join('\n'),
        threads: [
          {
            id: 't1',
            anchor: { path: 'src/app/view/core.rs', side: 'new', line: 11 },
            messages: [
              {
                id: 'm1',
                author: { kind: 'agent', name: 'Vis' },
                body: 'The close reason is now part of the record.',
                created_at: 1,
              },
            ],
            draft: 'Keep the old arity for one release?',
          },
        ],
      },
    ],
  });
  if (!view) throw new Error('the review fixture must be paintable');
  return view;
}

const app: AppNodeActions = {
  isReadOnly: false,
  draft: fn(async () => ({ status: 'saved' as const, seq: 4 })),
};

const meta = {
  title: 'Session/Artifacts/Code review',
  component: LiveViewPanel,
  parameters: { layout: 'padded' },
  args: { view: review(), inDialog: true, app },
} satisfies Meta<typeof LiveViewPanel>;

export default meta;

type Story = StoryObj<typeof meta>;

/** jsdom lays nothing out, so layout checks run only in a browser Storybook. */
function hasLayout(element: Element): boolean {
  return element.getBoundingClientRect().width > 0;
}

async function fits(canvasElement: HTMLElement) {
  const canvas = within(canvasElement);
  await expect(canvas.getByText('Keep the old arity for one release?')).toBeInTheDocument();
  if (!hasLayout(canvasElement)) return;
  const panel = canvasElement.querySelector<HTMLElement>('.live-view-panel')!;
  // The panel never scrolls sideways: only the code does.
  await expect(panel.scrollWidth).toBeLessThanOrEqual(panel.clientWidth + 1);
  const lines = canvasElement.querySelector<HTMLElement>('[data-diff-lines]')!;
  await expect(lines.clientWidth).toBeLessThanOrEqual(panel.clientWidth);
  const thread = canvas.getByRole('region', { name: /^Thread on/ });
  const file = thread.closest('section[aria-label]') as HTMLElement;
  // The thread takes the full width of its file under the line.
  await expect(thread.getBoundingClientRect().width).toBeGreaterThan(file.clientWidth * 0.85);
}

function width(px: string) {
  return [
    (Story: () => React.JSX.Element) => (
      <div style={{ width: '100%', maxWidth: px }}>
        <Story />
      </div>
    ),
  ];
}

/** A desktop: a keyboard activates a line number and saves a new comment. */
export const Default: Story = {
  decorators: width('64rem'),
  play: async ({ args, canvasElement }) => {
    await fits(canvasElement);
    const canvas = within(canvasElement);
    const line = canvas.getByRole('button', { name: /old line 11$/ });
    line.focus();
    await userEvent.keyboard('{Enter}');
    await userEvent.click(canvas.getByRole('button', { name: 'Add comment' }));
    await userEvent.type(canvas.getByRole('textbox', { name: /^Comment on/ }), 'Why remove it?');
    await userEvent.click(canvas.getByRole('button', { name: 'Comment' }));
    await expect(args.app?.draft).toHaveBeenCalledWith('review', {
      anchor: { path: 'src/app/view/core.rs', side: 'old', line: 11 },
      body: 'Why remove it?',
    });
    await expect(canvas.queryByRole('textbox')).not.toBeInTheDocument();
  },
};

/** Two hunks of one file and a new file: hunk separators count the hidden lines. */
function manyFiles(): LiveView {
  const view = liveViewFromWire({
    id: 'app-review-many',
    title: 'Code review',
    placement: 'attachment',
    seq: 2,
    nodes: [
      {
        id: 'review',
        type: 'diff',
        label: 'Review',
        patch: [
          'diff --git a/src/lib/format.ts b/src/lib/format.ts',
          '--- a/src/lib/format.ts',
          '+++ b/src/lib/format.ts',
          '@@ -4,3 +4,3 @@ export function money(value: number) {',
          "   const unit = 'EUR';",
          '-  return `${value.toFixed(2)} ${unit}`;',
          '+  return `${value.toFixed(2)}\u00a0${unit}`;',
          ' }',
          '@@ -14,4 +14,5 @@ export function percent(value: number) {',
          '   const scaled = value * 100;',
          '-  return `${scaled}%`;',
          '+  const fixed = scaled.toFixed(1);',
          '+  return `${fixed}%`;',
          ' }',
          'diff --git a/src/lib/format.test.ts b/src/lib/format.test.ts',
          'new file mode 100644',
          '--- /dev/null',
          '+++ b/src/lib/format.test.ts',
          '@@ -0,0 +1,3 @@',
          "+it('keeps the unit on the line of the number', () => {",
          "+  expect(money(2)).toBe('2.00\u00a0EUR');",
          '+});',
        ].join('\n'),
        threads: [],
      },
    ],
  });
  if (!view) throw new Error('the many files fixture must be paintable');
  return view;
}

/** Two files, a hunk separator, word tints and a folded file on a press of its band. */
export const ManyFiles: Story = {
  decorators: width('64rem'),
  args: { view: manyFiles(), app },
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement);
    await expect(canvas.getByText('7 unmodified lines')).toBeVisible();
    await userEvent.click(canvas.getByRole('button', { name: 'Fold src/lib/format.test.ts' }));
    await expect(canvas.getByRole('button', { name: 'Unfold src/lib/format.test.ts' })).toHaveAttribute(
      'aria-expanded',
      'false',
    );
  },
};

/** Split keeps old lines on the left and new lines on the right. */
export const Split: Story = {
  args: { view: manyFiles(), app },
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement);
    await expect(canvas.getByRole('button', { name: 'Wrap' })).toHaveAttribute('aria-pressed', 'false');
    await userEvent.click(canvas.getByRole('button', { name: 'Split' }));
    await expect(canvas.getByRole('button', { name: 'Split' })).toHaveAttribute('aria-pressed', 'true');
    await expect(canvasElement.querySelector('[data-split="true"]')).toBeInTheDocument();
    if (hasLayout(canvasElement)) {
      const rows = [...canvasElement.querySelectorAll('.diff-table tr')];
      await expect(rows.length).toBeGreaterThan(0);
      for (const row of rows) {
        const height = row.getBoundingClientRect().height;
        await expect(height).toBeGreaterThanOrEqual(20);
        await expect(height % 20).toBeLessThan(0.5);
      }
    }
  },
};

/** Report: on a phone the line counts stood alone under the name, away from the counts of the files. */
export const PhoneToolbar: Story = {
  decorators: width('390px'),
  args: { view: manyFiles(), app },
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement);
    await expect(canvas.getAllByText('Review')).toHaveLength(1);
    if (!hasLayout(canvasElement)) return;
    const name = canvas.getByText('Review').getBoundingClientRect();
    const total = canvasElement.querySelector('.diff-toolbar .diff-stat')!.getBoundingClientRect();
    // The name and the line counts share the first row of the toolbar.
    await expect(Math.abs(total.top - name.top)).toBeLessThan(4);
    const ofFile = canvasElement.querySelector('.diff-file-header .diff-stat')!.getBoundingClientRect();
    await expect(Math.abs(total.right - ofFile.right)).toBeLessThan(1);
  },
};

/**
 * Report: on a phone, unwrapped split numbers lay over the code of the other side, and the
 * seam between the sides stood at a different place in each hunk.
 */
export const SplitPhone: Story = {
  decorators: width('390px'),
  args: { view: manyFiles(), app },
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement);
    await userEvent.click(canvas.getByRole('button', { name: 'Split' }));
    if (!hasLayout(canvasElement)) return;
    await waitFor(() => expect(canvasElement.querySelector('.diff-table td:nth-child(4)')).not.toBeNull());
    const scroller = canvasElement.querySelector<HTMLElement>('[data-diff-scroll]')!;
    await expect(scroller.scrollWidth).toBeGreaterThan(scroller.clientWidth);
    const seams = [...scroller.querySelectorAll('.diff-table')].map(
      (table) => table.querySelector('td:nth-child(3)')!.getBoundingClientRect().left,
    );
    await expect(seams.length).toBeGreaterThan(1);
    for (const seam of seams) await expect(Math.abs(seam - seams[0]!)).toBeLessThan(1);
    let checked = 0;
    for (const left of [0, 400, scroller.scrollWidth]) {
      scroller.scrollLeft = left;
      for (const row of canvasElement.querySelectorAll('.diff-table tr')) {
        const cells = [...row.children].map((cell) => cell.getBoundingClientRect());
        if (cells.length !== 4) continue;
        checked += 1;
        // Each column starts where the column before it ends.
        for (let at = 1; at < 4; at += 1) {
          await expect(cells[at]!.left).toBeGreaterThanOrEqual(cells[at - 1]!.right - 1);
        }
      }
    }
    await expect(checked).toBeGreaterThan(0);
  },
};

/** The tree opens a folded file before it scrolls to that file. */
export const FileTree: Story = {
  args: { view: manyFiles(), app },
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement);
    await userEvent.click(canvas.getByRole('button', { name: 'Files' }));
    await userEvent.click(canvas.getByRole('button', { name: 'Collapse all' }));
    const tree = within(canvas.getByRole('navigation', { name: 'Changed files' }));
    await userEvent.click(tree.getByRole('button', { name: /format.test.ts/ }));
    await expect(canvas.getByRole('button', { name: 'Fold src/lib/format.test.ts' })).toHaveAttribute(
      'aria-expanded',
      'true',
    );
  },
};

/** Report: phone gutter targets overlapped and opened comments on the next line. */
export const LineTargets: Story = {
  args: { view: manyFiles(), app },
  play: async ({ canvasElement }) => {
    const canvas = within(canvasElement);
    const names = [...canvasElement.querySelectorAll<HTMLButtonElement>('.diff-line-button')].map(
      (button) => button.getAttribute('aria-label')!,
    );
    await expect(names.length).toBeGreaterThan(0);
    if (!hasLayout(canvasElement)) return;
    for (const name of names) {
      const button = canvas.getByRole('button', { name });
      button.scrollIntoView({ block: 'center' });
      const box = button.getBoundingClientRect();
      const hit = document.elementFromPoint(box.x + box.width / 2, box.y + box.height / 2);
      await expect(hit?.closest('button')).toBe(button);
      await userEvent.click(hit!);
      await userEvent.click(canvas.getByRole('button', { name: 'Add comment' }));
      const editor = canvas.getByRole('textbox', { name: name.replace(' old line ', ' line ') });
      await expect(editor).toBeVisible();
      await userEvent.click(canvas.getByRole('button', { name: 'Cancel' }));
    }
  },
};

/** The review panel with its toolbar, in a 540px panel width. */
export const ReviewPanel: Story = {
  decorators: width('540px'),
  render: ({ view }) => <ReviewPanelFixture view={view} />,
  args: {
    view: { ...review(), nodes: [{ id: 'review', type: 'diff', patch: REVIEW_PATCH, threads: [] }] },
    app,
  },
};

/** One toolbar button of the review app. */
const command = (id: string, label: string, variant: 'primary' | 'secondary' | 'destructive' = 'secondary') => ({
  id,
  type: 'button' as const,
  label,
  action: 'activate' as const,
  variant,
  is_disabled: false,
  clicks: 0,
});

/** The toolbar that the review app puts in its diff: the scope and Git menus, and an actions menu with the file menu. */
const REVIEW_TOOLBAR: LiveDiffNode['children'] = [
  {
    id: 'scope',
    type: 'menu',
    label: 'This session',
    children: [
      command('session', 'This session'),
      command('all', 'All changes'),
      command('uncommitted', 'Uncommitted'),
      command('branch', 'Against base branch'),
      command('checkpoint-2', 'Checkpoint #2'),
    ],
  },
  {
    id: 'git-actions',
    type: 'menu',
    label: 'Git · main ↑0 ↓0',
    children: [command('git-commit', 'Commit'), command('git-push', 'Push')],
  },
  {
    id: 'actions',
    type: 'menu',
    label: 'Actions',
    icon: 'more',
    children: [
      {
        id: 'file',
        type: 'menu',
        label: 'All files',
        children: [command('file-all', 'All files'), command('file:src/app.ts', 'src/app.ts')],
      },
      command('refresh', 'Refresh'),
      command('checks', 'Run checks', 'primary'),
      command('tests', 'Run tests'),
      command('ai', 'AI review'),
      command('full', 'Show full files'),
      command('undo-file', 'Undo file', 'destructive'),
      command('undo', 'Undo checkpoint', 'destructive'),
    ],
  },
];

/**
 * An interactive review fixture: save a draft and keep its anchored card. A null body removes it.
 * The diff stands in a live view, as in the app: its panel is the pane that the toolbar measures.
 */
function ReviewPanelFixture({ view }: { view: LiveView }) {
  const [node, setNode] = useState<LiveDiffNode>({
    id: 'review',
    type: 'diff',
    patch: REVIEW_PATCH,
    old_revision: 'origin/main@73b88232',
    threads: [],
    children: REVIEW_TOOLBAR,
  });
  const actions: AppNodeActions = {
    isReadOnly: false,
    draft: async (_nodeId, target) => {
      const id = crypto.randomUUID();
      setNode((held) => {
        const existing = held.threads.find((t) =>
          target.threadId ? t.id === target.threadId : sameAnchor(t.anchor, target.anchor),
        );
        // Blank text keeps an empty draft only on a thread with messages, like the host.
        const isKept = target.body !== null && (target.body.trim() !== '' || Boolean(existing?.messages.length));
        const body = isKept ? (target.body ?? undefined) : undefined;
        const threads = existing
          ? held.threads
              .map((t) => (t.id === existing.id ? { ...t, draft: body } : t))
              .filter((t) => t.messages.length > 0 || t.draft !== undefined)
          : body
            ? [...held.threads, { id, anchor: target.anchor, messages: [], draft: body }]
            : held.threads;
        return { ...held, threads };
      });
      return { status: 'saved', seq: 4 };
    },
  };
  // The pane header of the app frame: its band holds the scope and Git menus.
  const [slot, setSlot] = useState<HTMLElement | null>(null);
  return (
    <section className="app-header-container flex min-w-0 flex-col bg-panel">
      <PaneHeader
        title="Review"
        leading={<BandButton label="Back" onClick={() => {}}><ChevronIcon back className="size-4" /></BandButton>}
        actions={<span ref={setSlot} className="contents" />}
      />
      <BandSlotContext value={slot}>
        <LiveViewPanel view={{ ...view, nodes: [node] }} app={actions} onActivate={() => {}} inDialog />
      </BandSlotContext>
    </section>
  );
}

/** An empty selection has no file headers or line controls. */
export const NoChanges: Story = {
  decorators: width('540px'),
  render: () => <DiffNodeView node={{ id: 'review', type: 'diff', patch: '', threads: [] }} />,
};
