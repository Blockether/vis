import type { Meta, StoryObj } from '@storybook/react-vite';
import { expect, fn, userEvent, waitFor, within } from 'storybook/test';

import {
  STORY_COMPOSER_CLIENT as client,
  STORY_COMPOSER_SESSION as session,
  STORY_COMPOSER_SUBSCRIPTIONS as subscriptions,
  STORY_OUTLINE_CLIENT,
  STORY_OUTLINE_SESSION,
  STORY_OUTLINE_TURNS,
} from '../dev/story-data';
import { draftMessageKey, hydrateDraftMessages, writeDraftMessage } from '../lib/draft-messages';
import { SessionScreen } from './SessionScreen';

const meta = {
  title: 'Session/Screen',
  component: SessionScreen,
  parameters: { layout: 'fullscreen' },
  decorators: [
    (Story) => (
      <div className="flex h-dvh w-full flex-col bg-page">
        <Story />
      </div>
    ),
  ],
  beforeEach: async () => {
    await hydrateDraftMessages();
    writeDraftMessage(draftMessageKey(client.base, session.id), { text: '' });
  },
  args: {
    client,
    subscriptions,
    sid: session.id,
    onBack: fn(),
    onOpenSession: fn(),
  },
} satisfies Meta<typeof SessionScreen>;

export default meta;
type Story = StoryObj<typeof meta>;

/** Native typing stays independent of the deferred screen snapshot. */
export const Typing: Story = {
  play: async ({ canvasElement }) => {
    const page = within(canvasElement);
    const composer = await page.findByRole('textbox', { name: 'Message Vis' });
    await expect(composer).toHaveAttribute('spellcheck', 'false');
    await expect(composer).toHaveAttribute('autocorrect', 'off');
    await expect(composer).toHaveAttribute('autocapitalize', 'none');
    const text = 'Keep --budget, — prose, – ranges and "quotes" unchanged. Żółć, gęślą jaźń.';
    await userEvent.type(composer, text);
    await expect(composer).toHaveValue(text);
    await expect((composer as HTMLTextAreaElement).defaultValue).toBe('');
    await expect(composer).toHaveFocus();

    await userEvent.clear(composer);
    await userEvent.type(composer, '/relo');
    await userEvent.click(await page.findByText('/reload'));
    await expect(composer).toHaveValue('/reload ');
    await expect(composer).toHaveFocus();
    await userEvent.clear(composer);
    await userEvent.type(composer, text);
    await expect(composer).toHaveValue(text);
  },
};

const emptySession = { ...session, turn_count: 0 };
const emptyClient = new Proxy(client, {
  get(target, key) {
    switch (key) {
      case 'cachedSession': return () => emptySession;
      case 'session': return async () => emptySession;
      case 'cachedTranscript': return () => [];
      case 'transcript':
      case 'transcriptWindow': return async () => [];
      default: return Reflect.get(target, key);
    }
  },
});

export const Empty: Story = {
  args: { client: emptyClient },
  play: async ({ canvas }) => {
    await expect(await canvas.findByText('What would you like to work on?')).toBeVisible();
  },
};

/** File intake, stable labels and keyboard removal share the same editor. */
export const AttachedImages: Story = {
  play: async ({ canvasElement }) => {
    const page = within(canvasElement);
    const composer = await page.findByRole('textbox', { name: 'Message Vis' });
    const input = page.getByLabelText('Choose attachment files');
    const pixel = Uint8Array.from(
      atob('iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNkYAAAAAYAAjCB0C8AAAAASUVORK5CYII='),
      (char) => char.charCodeAt(0),
    );
    const blob = new Blob([pixel], { type: 'image/png' });
    await userEvent.type(composer, 'Compare these: ');
    await userEvent.upload(input, new File([blob], 'first.png', { type: 'image/png' }));
    await expect(await page.findByText('[IMAGE #1]')).toBeVisible();
    await userEvent.upload(input, new File([blob], 'second.png', { type: 'image/png' }));
    await expect(await page.findByText('[IMAGE #2]')).toBeVisible();
    await userEvent.click(page.getByRole('button', { name: 'Remove first.png' }));
    await expect(composer).toHaveValue('Compare these:  [IMAGE #2]');
    await userEvent.click(composer);
    await userEvent.keyboard('{End}{Backspace}');
    await expect(page.queryByRole('button', { name: 'Remove second.png' })).not.toBeInTheDocument();
    await userEvent.upload(input, new File([blob], 'third.png', { type: 'image/png' }));
    await expect(await page.findByText('[IMAGE #1]')).toBeVisible();
    await expect(composer).toHaveValue('Compare these:  [IMAGE #1]');
  },
};

/**
 * The transcript outline over a session of eight turns (Blockether/vis#316). The
 * rail stands at the right edge of the reading column. The session opens at its
 * newest turn, and picking the first prompt puts that turn at the top.
 */
export const Outline: Story = {
  args: { client: STORY_OUTLINE_CLIENT, sid: STORY_OUTLINE_SESSION.id },
  play: async ({ canvasElement }) => {
    const page = within(canvasElement);
    const rail = await page.findByRole('button', { name: 'Jump to a message' });
    const transcript = page.getByRole('region', { name: 'Transcript' });
    await waitFor(() =>
      expect(transcript.querySelectorAll('[data-turn-id]')).toHaveLength(STORY_OUTLINE_TURNS.length),
    );

    await userEvent.click(rail);
    const panel = await within(document.body).findByRole('dialog', { name: 'Jump to a message' });
    const rows = within(panel).getAllByRole('button');
    await expect(rows).toHaveLength(STORY_OUTLINE_TURNS.length);
    await waitFor(() => expect(rows.at(-1)).toHaveAttribute('aria-current', 'true'));

    await userEvent.click(rows[0]);
    const first = transcript.querySelector('[data-turn-id="outline-1"]')!;
    await waitFor(() => {
      const offset = first.getBoundingClientRect().top - transcript.getBoundingClientRect().top;
      expect(offset).toBeGreaterThanOrEqual(0);
      expect(offset).toBeLessThan(40);
    });
  },
};

/**
 * Three `vis.notice` toasts in the top-left corner of the session: a success with a
 * title and its extension, a warning and a plain info notice. The newest is on top.
 */
export const Toasts: Story = {
  args: {
    client: STORY_OUTLINE_CLIENT,
    sid: STORY_OUTLINE_SESSION.id,
    subscriptions: {
      ...subscriptions,
      subscribeSession: (sid: string, onEvent: (event: Record<string, unknown>) => void) => {
        const notices = [
          { notice_id: 'index', level: 'info', extension: 'graphify', text: 'Indexing 1,284 files for search' },
          {
            notice_id: 'limit',
            level: 'warn',
            title: 'Rate limit',
            text: 'anthropic-coding-plan is close to its 5-hour limit (92%). New turns may wait.',
          },
          {
            notice_id: 'deploy',
            level: 'success',
            title: 'Deploy finished',
            extension: 'deploy-tools',
            text: 'staging.docs.blockether.com is live. 214 pages uploaded in 38 s.',
          },
        ];
        const timer = window.setTimeout(() => {
          notices.forEach((notice, seq) =>
            onEvent({ type: 'notification', session_id: sid, seq, duration_ms: 60000, ...notice }),
          );
        }, 0);
        return () => window.clearTimeout(timer);
      },
    } as unknown as typeof subscriptions,
  },
};
