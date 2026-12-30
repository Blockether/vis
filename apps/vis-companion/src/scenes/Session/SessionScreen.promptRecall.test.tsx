// @vitest-environment jsdom
import { fireEvent, screen, waitFor } from '@testing-library/react';
import { describe, expect, it, vi } from 'vitest';

import { renderSessionScreen, turnRow } from './session-screen-harness';

const row = (turn_id: string, request: string, request_kind?: 'user' | 'council') => turnRow({
  turn_id,
  request,
  request_kind,
  content: [{ id: `${turn_id}-answer`, type: 'prose', markdown: `Answer to ${request}` }],
});

// Issue #372: the up arrow in the composer recalls the previous prompt, like a
// shell, and the down arrow steps forward again to an empty composer.
describe('prompt recall in the composer', () => {
  function mount(submitTurn?: () => Promise<unknown>) {
    const rows = [
      row('t1', 'first prompt'),
      row('t2', 'a peer asked this', 'council'),
      row('t3', 'second prompt'),
    ];
    renderSessionScreen({
      client: {
        cachedTranscript: () => rows,
        transcript: () => Promise.resolve(rows),
        ...(submitTurn ? { submitTurn } : {}),
      },
    });
  }

  function press(composer: HTMLTextAreaElement, key: 'ArrowUp' | 'ArrowDown') {
    return fireEvent.keyDown(composer, { key });
  }

  it('steps back through the earlier prompts and forward to an empty composer', async () => {
    mount();
    const composer = (await screen.findByLabelText('Message Vis')) as HTMLTextAreaElement;
    await screen.findByText('second prompt');

    expect(press(composer, 'ArrowUp')).toBe(false);
    expect(composer.value).toBe('second prompt');
    press(composer, 'ArrowUp');
    expect(composer.value).toBe('first prompt');
    // The oldest prompt stays; the arrow moves nothing.
    expect(press(composer, 'ArrowUp')).toBe(true);
    expect(composer.value).toBe('first prompt');

    press(composer, 'ArrowDown');
    expect(composer.value).toBe('second prompt');
    press(composer, 'ArrowDown');
    expect(composer.value).toBe('');
    expect(press(composer, 'ArrowDown')).toBe(true);
  });

  it('puts a typed draft aside and gives it back', async () => {
    mount();
    const composer = (await screen.findByLabelText('Message Vis')) as HTMLTextAreaElement;
    await screen.findByText('second prompt');
    fireEvent.change(composer, { target: { value: 'half typed' } });

    press(composer, 'ArrowUp');
    expect(composer.value).toBe('second prompt');
    press(composer, 'ArrowDown');
    await waitFor(() => expect(composer.value).toBe('half typed'));
  });

  it('moves up a wrapped row of chips before recalling a prompt', async () => {
    mount();
    const composer = (await screen.findByLabelText('Message Vis')) as HTMLTextAreaElement;
    await screen.findByText('second prompt');
    composer.focus();
    fireEvent.input(composer, { target: { value: '' } });
    for (const body of ['one', 'two']) {
      fireEvent.paste(composer, { clipboardData: { files: [], getData: () => `${body}\n`.repeat(50) } });
    }
    const draft = composer.value;
    const hosts = composer.querySelectorAll<HTMLElement>('[data-mark]');
    expect(hosts).toHaveLength(2);
    hosts.forEach((host, i) => vi.spyOn(host, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, i * 16, 90, 16)));
    press(composer, 'ArrowUp');
    expect(composer.value).toBe(draft);
    expect(composer.selectionStart).toBe(hosts[0].dataset.mark!.length);
    press(composer, 'ArrowUp');
    expect(composer.value).toBe('second prompt');
    press(composer, 'ArrowDown');
    expect(composer.value).toBe(draft);
    fireEvent.input(composer, { target: { value: '' } });
  });

  it('moves the caret between lines before it recalls', async () => {
    mount();
    const composer = (await screen.findByLabelText('Message Vis')) as HTMLTextAreaElement;
    await screen.findByText('second prompt');
    fireEvent.change(composer, { target: { value: 'line one\nline two' } });
    composer.setSelectionRange(12, 12);

    expect(press(composer, 'ArrowUp')).toBe(true);
    expect(composer.value).toBe('line one\nline two');
  });

  // Reported: ↑ after a cancelled turn brought back `[IMAGE:aaaaaaaaaaaa]` with no picture behind it.
  it('brings back the images of a recalled prompt, and the draft keeps its own', async () => {
    const image = { id: 'a1', filename: 'shot.png', media_type: 'image/png', size: 4, reference: '[IMAGE:aaaaaaaaaaaa]' };
    const rows = [{ ...row('t1', 'look [IMAGE:aaaaaaaaaaaa]'), attachments: [image] }];
    const fetchTurnAttachments = vi.fn(async () => [{ ...image, base64: 'iVBORw==' }]);
    renderSessionScreen({
      client: { cachedTranscript: () => rows, transcript: () => Promise.resolve(rows), fetchTurnAttachments },
    });
    const composer = (await screen.findByLabelText('Message Vis')) as HTMLTextAreaElement;
    await screen.findByText('Answer to look [IMAGE:aaaaaaaaaaaa]');
    // An earlier test leaves its draft stored for this session.
    fireEvent.change(composer, { target: { value: '' } });

    press(composer, 'ArrowUp');
    expect(composer.value).toBe('look [IMAGE:aaaaaaaaaaaa]');
    expect(fetchTurnAttachments).toHaveBeenCalledWith('s1', 't1');
    expect(await screen.findByRole('button', { name: 'Remove shot.png' })).toBeInTheDocument();

    press(composer, 'ArrowDown');
    expect(composer.value).toBe('');
    await waitFor(() => expect(screen.queryByRole('button', { name: 'Remove shot.png' })).toBeNull());
  });

  it('recalls a prompt sent in this visit while its turn runs', async () => {
    mount(() => new Promise(() => {}));
    const composer = (await screen.findByLabelText('Message Vis')) as HTMLTextAreaElement;
    await screen.findByText('second prompt');
    fireEvent.change(composer, { target: { value: 'third prompt' } });
    fireEvent.click(screen.getByRole('button', { name: 'Send message' }));
    await waitFor(() => expect(composer.value).toBe(''));

    press(composer, 'ArrowUp');
    expect(composer.value).toBe('third prompt');
    press(composer, 'ArrowUp');
    expect(composer.value).toBe('second prompt');
  });
});
