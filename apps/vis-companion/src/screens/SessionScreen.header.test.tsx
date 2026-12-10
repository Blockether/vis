// @vitest-environment jsdom
import { describe, expect, it } from 'vitest';
import { fireEvent, screen, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';

import { renderSessionScreen, sessionFixture } from './session-screen-harness';

// Regression, user report (a tablet showed a full band of composer chrome under
// the open artifacts sheet): the sheet covered the transcript and left the
// composer standing under it — chrome for a message nobody is writing, and on a
// tablet the biggest thing on a screen that is not about it.
describe('the composer under an open artifacts sheet', () => {
  it('is hidden while the sheet is open, and comes back when it closes', async () => {
    const user = userEvent.setup();
    renderSessionScreen({
      session: sessionFixture({ turn_count: 1 }),
      client: {
        sessionArtifacts: () =>
          Promise.resolve([
            {
              index: 0,
              turn: 1,
              iteration_id: 'i1',
              kind: 'image',
              media_type: 'image/png',
              filename: 'chart.png',
              version: 1,
              size: 128,
            },
          ]),
      },
    });

    const composer = document.querySelector('footer');
    expect(composer).toBeVisible();
    expect(composer).not.toHaveClass('hidden');

    await user.click(await screen.findByRole('button', { name: /^Session actions/ }));
    await user.click(screen.getByRole('button', { name: 'Open artifacts' }));
    expect(composer).toHaveClass('hidden');

    await user.click(screen.getByRole('button', { name: /close/i }));
    expect(composer).not.toHaveClass('hidden');
  });

  // Regression: opening an artifact hid the controls of the voice conversation.
  it('keeps the hands-free controls on the artifact surface', async () => {
    const user = userEvent.setup();
    const capabilities = {
      version: 1,
      features: {
        voice: { enabled: true, model: { status: 'ready' } },
        attachments: { max_files: 8, media_types: ['image/*'] },
      },
    };
    renderSessionScreen({
      session: sessionFixture({ turn_count: 1 }),
      client: {
        cachedCapabilities: () => capabilities,
        capabilities: () => Promise.resolve(capabilities),
        sessionArtifacts: () =>
          Promise.resolve([
            {
              index: 0,
              turn: 1,
              iteration_id: 'i1',
              kind: 'document',
              media_type: 'text/markdown',
              filename: 'notes.md',
              version: 1,
              size: 128,
            },
          ]),
      },
    });

    fireEvent.contextMenu(screen.getByRole('button', { name: /dictate message/i }));
    const voicePanel = await screen.findByRole('region', { name: 'Hands-free voice' });
    expect(within(voicePanel).getByRole('button', { name: 'Retry voice' })).toBeVisible();

    await user.click(await screen.findByRole('button', { name: /^Session actions/ }));
    await user.click(screen.getByRole('button', { name: 'Open artifacts' }));
    const surface = screen.getByRole('region', {
      name: 'Artifacts produced by the model',
    });
    await user.click(await within(surface).findByRole('button', { name: /^open notes\.md/i }));
    expect(await screen.findByRole('dialog', { name: 'notes.md' })).toBeVisible();
    const overlayVoice = within(surface).getByRole('region', { name: 'Hands-free voice' });
    expect(within(overlayVoice).getByRole('button', { name: 'Retry voice' })).toBeVisible();
  });
});

// Regression, user report from a phone (paraphrased: on iOS the heading's
// elements stand at a different height than everywhere else, and the boxes of
// the session screen's chrome change): this band cleared the notch with padding
// on the SAME box that spells `min-h-13`, and a min-height is a BORDER-BOX
// minimum — so the inset was subtracted from the band instead of standing over
// it. Measured at 390px with a 59px top inset the row collapsed to the 46px the
// title block happened to need, taking `BackButton` — which stretches to that
// row — from 51px to 46px, while the same header off a notch kept its full
// height. With the floor gone the heading also FOLLOWED its content, so anything
// that changed the title block moved the whole band on a phone and nowhere else.
// `DialogHeader isUnderNotch` clears a notch the same way.

// User request: only the leader gives a subagent work. The subagent header shows its path.
describe('a subagent session', () => {
  it('has no composer, and its header names the path from the leader', async () => {
    renderSessionScreen({
      session: sessionFixture({ title: 'Fix the parser', agent: { role: 'subagent', parent_id: 'lead', leader_id: 'lead' } }),
      client: {},
    });
    expect(await screen.findByRole('heading', { name: 'leader → Fix the parser' })).toBeInTheDocument();
    expect(screen.queryByRole('textbox', { name: 'Message Vis' })).toBeNull();
    expect(screen.queryByRole('button', { name: /^(Send|Queue) message$/ })).toBeNull();
  });

  // User request: the back chevron of a subagent session leads to its parent, one mark beside
  // both header lines, not a second chevron next to the way back to the list. The mark is the
  // pointer twin of the path, so the test taps it as a thumb does.
  it('goes back to its parent from the phone back chevron', async () => {
    const opened: string[] = [];
    renderSessionScreen({
      session: sessionFixture({ title: 'Fix the parser', agent: { role: 'subagent', parent_id: 'lead', leader_id: 'lead' } }),
      client: {},
      onOpenSession: (sid) => void opened.push(sid),
    });
    await screen.findByRole('heading', { name: 'leader → Fix the parser' });
    const marks = document.querySelectorAll('header > button[data-parent-link]');
    expect(marks).toHaveLength(1);
    fireEvent.click(marks[0]);
    expect(opened).toEqual(['lead']);
    expect(screen.queryByRole('button', { name: 'Back to sessions' })).toBeNull();
  });
});
