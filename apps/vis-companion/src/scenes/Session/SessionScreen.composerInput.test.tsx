// @vitest-environment jsdom
import { act, fireEvent, screen, waitFor } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { flushSync } from 'react-dom';
import { describe, expect, it, vi } from 'vitest';

import * as sessionHeader from '@/scenes/SessionHeader/SessionHeader';
import { draftMessageKey, peekDraftMessage } from '@/lib/draft-messages';
import type { ComposerEditorElement } from '@/components/ComposerEditor/composer-box';
import { editNatively, renderSessionScreen, sessionFixture, subscriptionHub } from './session-screen-harness';
import { sseEvent } from '@/test-events';

// Regression: typing lag was reported with both English and Polish keyboards.
// Native edits must not also rebuild the box on every input: the screen reads the
// text the browser typed and leaves the box's own text node alone.
describe('native composer input', () => {
  it('restores a background suggestion only in its session and drops it after acceptance', async () => {
    const suggestions = new Map<string, { tid: string; text: string }>();
    const view = renderSessionScreen({ subscriptions: {
      promptSuggestion: (sid: string) => suggestions.get(sid),
      dismissPromptSuggestion: (sid: string) => suggestions.delete(sid),
    } });
    view.rerenderSession('other');
    suggestions.set('s1', { tid: 't', text: 'Run tests' });
    expect(screen.queryByText('Run tests')).toBeNull();
    view.rerenderSession('s1');
    fireEvent.click(await screen.findByRole('button', { name: 'Suggestion: Run tests' }));
    expect(suggestions.has('s1')).toBe(false);
    editNatively(screen.getByLabelText('Message Vis') as ComposerEditorElement, '');
  });

  it.each(['before', 'during'])('restores a suggestion received %s typing on Escape', async (when) => {
    const hub = subscriptionHub();
    renderSessionScreen({ subscriptions: hub });
    const composer = screen.getByLabelText('Message Vis') as ComposerEditorElement;
    vi.useFakeTimers();
    try {
      const suggest = () => act(() => {
        hub.emit(sseEvent('session.prompt_suggested', { turn_id: 't', text: 'Run tests', seq: 2 }));
        vi.advanceTimersByTime(250);
      });
      act(() => { hub.emit(sseEvent('turn.completed', { turn_id: 't', seq: 1 })); });
      if (when === 'before') suggest();
      act(() => { editNatively(composer, 'draft'); });
      if (when === 'during') suggest();
    } finally {
      vi.useRealTimers();
    }
    expect(screen.queryByRole('button', { name: 'Suggestion: Run tests' })).toBeNull();
    fireEvent.keyDown(composer, { key: 'Escape' });
    expect(composer.value).toBe('');
    expect(await screen.findByRole('button', { name: 'Suggestion: Run tests' })).toBeVisible();
  });

  it('restores the suggestion after the last Backspace and accepts it with Tab', async () => {
    const user = userEvent.setup();
    const hub = subscriptionHub();
    renderSessionScreen({ subscriptions: hub });
    const composer = screen.getByLabelText('Message Vis') as ComposerEditorElement;
    const hint = { name: 'Suggestion: Run tests' };
    act(() => {
      hub.emit(sseEvent('turn.completed', { turn_id: 't', seq: 1 }));
      hub.emit(sseEvent('session.prompt_suggested', { turn_id: 't', text: 'Run tests', seq: 2 }));
    });
    expect(await screen.findByRole('button', hint)).toBeVisible();

    await user.click(composer);
    await user.keyboard('ab{Backspace}');
    expect(composer.value).toBe('a');
    expect(screen.queryByRole('button', hint)).toBeNull();

    await user.keyboard('{Backspace}');
    expect(composer.value).toBe('');
    expect(await screen.findByRole('button', hint)).toBeVisible();

    await user.keyboard('{Tab}');
    expect(composer.value).toBe('Run tests');
    expect(composer).toHaveFocus();
    expect(screen.queryByRole('button', hint)).toBeNull();
    editNatively(composer, '');
  });

  it.each(['Tab', 'click'])('inserts a suggestion only on %s', async (method) => {
    const suggestion = 'Dodaj testy ' + 'dla długiej podpowiedzi '.repeat(8).trim();
    const hub = subscriptionHub();
    renderSessionScreen({ subscriptions: hub });
    const composer = screen.getByLabelText('Message Vis') as ComposerEditorElement;
    act(() => {
      hub.emit(sseEvent('turn.completed', { turn_id: 't', seq: 1 }));
      hub.emit(sseEvent('session.prompt_suggested', { turn_id: 't', text: suggestion, seq: 2 }));
    });
    const hint = await screen.findByRole('button', { name: `Suggestion: ${suggestion}` });
    // User report: the suggestion stood apart from the box. Codex shows it as ghost
    // text in the empty box, with one square pill that never breaks over a line.
    const ghost = hint.closest('[data-suggestion]')!;
    expect(ghost.parentElement).toBe(composer.parentElement);
    for (const element of [composer, ghost]) {
      expect(element).toHaveClass('type-composer');
      expect(element).not.toHaveClass('rhythm-row');
    }
    expect(ghost).toHaveClass('pointer-events-none', 'text-dialog-hint', 'col-start-1', 'row-start-1');
    // Only the text may be clipped. Touch users need the button on the next line.
    expect(ghost).toHaveClass('flex-wrap');
    expect(ghost.className).not.toMatch(/line-clamp-/);
    expect(screen.getByText(suggestion)).toHaveClass('line-clamp-3');
    expect(composer).toHaveClass('col-start-1', 'row-start-1');
    expect(composer.dataset.placeholder).toBe('');
    expect(hint).toHaveClass('inline-block', 'whitespace-nowrap', 'pointer-events-auto');
    expect(hint.className).not.toMatch(/rounded/);
    // User report: the pill had smaller letters than the suggestion.
    expect(hint).toHaveClass('type-composer');
    expect(hint.className.match(/\btype-[\w-]+/g)).toEqual(['type-composer']);
    // Touch has no Tab key: the pill says tap there.
    expect(screen.getByText('Tap to accept')).toHaveClass('mouse:hidden');
    expect(screen.getByText('Tab to accept')).toHaveClass('hidden', 'mouse:inline');
    expect(composer.value).toBe('');
    if (method === 'Tab') fireEvent.keyDown(composer, { key: 'Tab' });
    else fireEvent.click(hint);
    expect(composer.value).toBe(suggestion);
    expect(hint).not.toBeInTheDocument();
    editNatively(composer, '');
  });

  it.each(['Klawiatura nadal się zacina'])(
    'does not rebuild the box while typing %s',
    (text) => {
      renderSessionScreen();
      const composer = screen.getByLabelText('Message Vis') as ComposerEditorElement;
      composer.focus();
      editNatively(composer, text.slice(0, 1));
      const typed = composer.firstChild;
      const writes = vi.spyOn(composer, 'value', 'set');

      for (let length = 2; length <= text.length; length += 1) {
        editNatively(composer, text.slice(0, length));
      }

      expect(composer.value).toBe(text);
      expect([...composer.childNodes]).toEqual([typed]);
      expect(writes).not.toHaveBeenCalled();
      writes.mockRestore();
    },
  );

  it.each(['insertReplacementText', 'insertCompositionText'])(
    'keeps the native value and selection during %s',
    (inputType) => {
      const view = renderSessionScreen();
      const composer = screen.getByLabelText('Message Vis') as ComposerEditorElement;
      composer.focus();
      editNatively(composer, 'We are writng text');
      const valueWrites = vi.spyOn(composer, 'value', 'set');
      const composing = inputType === 'insertCompositionText';
      if (composing) fireEvent.compositionStart(composer);

      editNatively(composer, 'We are writing text', { caret: 14, inputType });
      view.rerenderSession('s1');
      if (composing) fireEvent.compositionEnd(composer);

      expect(composer.value).toBe('We are writing text');
      expect(composer.selectionStart).toBe(14);
      expect(composer.selectionEnd).toBe(14);
      expect(document.activeElement).toBe(composer);
      expect(valueWrites).not.toHaveBeenCalled();
      valueWrites.mockRestore();
    },
  );

  it.each([
    '/goal Verify the change —budget 3',
    'Keep — prose, – ranges and ‘quotes’.\nconst flag = "--budget";',
  ])('sends %s without rewriting punctuation', (text) => {
    const submitTurn = vi.fn((_sid: string, _request: string) =>
      Promise.resolve({ turn_id: 'literal-send', status: 'running' }),
    );
    renderSessionScreen({ client: { submitTurn } });
    const composer = screen.getByLabelText('Message Vis') as HTMLTextAreaElement;
    fireEvent.input(composer, { target: { value: text } });
    expect(composer.value).toBe(text);
    fireEvent.click(screen.getByRole('button', { name: 'Send message' }));
    expect(submitTurn.mock.calls[0]?.[1]).toBe(text);
  });

  it('keeps a long URL clickable and sends the full address', () => {
    const url = `https://example.org/?q=${'a'.repeat(100)}`;
    const submitTurn = vi.fn().mockResolvedValue({ turn_id: 'url', status: 'running' });
    renderSessionScreen({ client: { submitTurn } });
    const composer = screen.getByLabelText('Message Vis');
    fireEvent.paste(composer, { clipboardData: { files: [], getData: () => url } });
    expect(composer.querySelector('a')?.getAttribute('href')).toBe(url);
    fireEvent.click(screen.getByRole('button', { name: 'Send message' }));
    expect(submitTurn.mock.calls[0]?.[1]).toBe(url);
  });

  it('shows a pasted session title before sending its original marker', () => {
    const sid = '12f8ed34-e06b-4604-8a57-dc6cc791ffc1';
    const marker = `vis_session_id#${sid}`;
    const submitTurn = vi.fn().mockResolvedValue({ turn_id: 'session-link', status: 'running' });
    renderSessionScreen({ client: {
      submitTurn,
      cachedSession: (id: string) => id === sid ? sessionFixture({ id, title: 'Linked chat' }) : sessionFixture(),
    } });
    const composer = screen.getByLabelText('Message Vis');
    composer.focus();
    fireEvent.paste(composer, { clipboardData: { files: [], getData: () => marker } });
    expect(composer.querySelector('a')?.textContent).toBe('Linked chat');
    fireEvent.click(screen.getByRole('button', { name: 'Send message' }));
    expect(submitTurn.mock.calls[0]?.[1]).toBe(marker);
  });

  // WebKit issue #164077: a correction can precede its input notification.
  // Unrelated transcript renders must not write the stale React snapshot back.
  // User request: a thin rule parts the model from the send button.
  it('puts a rule between the model button and send', () => {
    renderSessionScreen();
    const rule = document.querySelector('[data-composer-rule]')!;
    expect(rule.previousElementSibling).toHaveAttribute('data-composer-controls');
    expect(rule.nextElementSibling).toBe(screen.getByRole('button', { name: 'Send message' }));
  });

  it('preserves a native correction before the input event arrives', () => {
    const view = renderSessionScreen();
    const composer = screen.getByLabelText('Message Vis') as HTMLTextAreaElement;
    fireEvent.input(composer, { target: { value: 'To będzie dlugie zdanie' } });
    composer.value = 'To będzie długie zdanie';
    composer.setSelectionRange(15, 15);

    view.rerenderSession('s1');

    expect(composer.value).toBe('To będzie długie zdanie');
    expect(composer.selectionStart).toBe(15);
  });

  it('restores the native draft when sending fails', async () => {
    const submitTurn = vi.fn(() => Promise.reject(new Error('Could not send')));
    renderSessionScreen({ client: { submitTurn } });
    const composer = screen.getByLabelText('Message Vis') as HTMLTextAreaElement;
    fireEvent.input(composer, { target: { value: 'Keep these words' } });

    fireEvent.click(screen.getByRole('button', { name: 'Send message' }));
    expect(composer.value).toBe('');

    await waitFor(() => expect(composer.value).toBe('Keep these words'));
  });

  it('does not carry native text into another session', () => {
    const view = renderSessionScreen();
    const composer = screen.getByLabelText('Message Vis') as HTMLTextAreaElement;
    fireEvent.input(composer, { target: { value: 'Only for this session' } });

    view.rerenderSession('another-composer');

    expect(screen.getByLabelText('Message Vis')).toBe(composer);
    expect(composer.value).toBe('');
  });

  // Regression: even an uncontrolled editor synchronously rendered the whole
  // session on each input and selection event, ahead of the keyboard's next frame.
  it('keeps screen rendering out of native input and selection delivery', async () => {
    const header = vi.spyOn(sessionHeader, 'SessionHeader');
    try {
      await act(async () => {
        renderSessionScreen();
      });
      const composer = screen.getByLabelText('Message Vis') as HTMLTextAreaElement;
      composer.focus();
      header.mockClear();

      act(() => {
        flushSync(() => {
          fireEvent.input(composer, {
            target: { value: 'Piszę bez przycięć' },
          });
          fireEvent.select(composer, {
            target: { selectionStart: 5, selectionEnd: 5 },
          });
        });
        expect(composer.value).toBe('Piszę bez przycięć');
        expect(header).not.toHaveBeenCalled();
      });
      expect(header).toHaveBeenCalled();
    } finally {
      header.mockRestore();
    }
  });

  it('records native text before a deferred screen render or navigation', async () => {
    const sid = 'input-before-render';
    await act(async () => {
      renderSessionScreen({ session: sessionFixture({ id: sid }) });
    });
    const composer = screen.getByLabelText('Message Vis') as HTMLTextAreaElement;
    const key = draftMessageKey('http://gateway.example.com', sid);

    act(() => {
      fireEvent.input(composer, {
        target: { value: 'Nie zgub tej wiadomości' },
      });
      expect(peekDraftMessage(key).text).toBe('Nie zgub tej wiadomości');
    });
  });
  it('does not overwrite a newer native correction when a typing render resumes', async () => {
    const sid = 'correction-during-render';
    await act(async () => {
      renderSessionScreen({ session: sessionFixture({ id: sid }) });
    });
    const composer = screen.getByLabelText('Message Vis') as HTMLTextAreaElement;
    act(() => {
      flushSync(() => {
        fireEvent.input(composer, { target: { value: 'Dlugie zdanie' } });
      });
      // WebKit can commit a correction before its next input notification.
      composer.value = 'Długie zdanie';
      composer.setSelectionRange(6, 6);
    });
    expect(composer.value).toBe('Długie zdanie');
    expect(composer.selectionStart).toBe(6);
    expect(peekDraftMessage(draftMessageKey('http://gateway.example.com', sid)).text).toBe(
      'Długie zdanie',
    );
  });

  it('sends and clears text before its first typing render commits', async () => {
    const submitTurn = vi.fn((_sid: string, _request: string) =>
      Promise.resolve({ turn_id: 'fast-send', status: 'running' }),
    );
    await act(async () => {
      renderSessionScreen({ client: { submitTurn } });
    });
    const composer = screen.getByLabelText('Message Vis') as HTMLTextAreaElement;
    act(() => {
      flushSync(() => {
        fireEvent.input(composer, { target: { value: 'Wyślij całe zdanie' } });
      });
      flushSync(() => {
        fireEvent.click(screen.getByRole('button', { name: 'Send message' }));
      });
      expect(composer.value).toBe('');
    });
    expect(submitTurn.mock.calls[0]?.[1]).toBe('Wyślij całe zdanie');
    expect(composer.value).toBe('');
  });

  it('inserts a collapsed paste into native text ahead of the rendering snapshot', async () => {
    await act(async () => {
      renderSessionScreen();
    });
    const composer = screen.getByLabelText('Message Vis') as HTMLTextAreaElement;
    act(() => {
      flushSync(() => {
        fireEvent.input(composer, { target: { value: 'Before  after' } });
      });
      composer.setSelectionRange(7, 7);
      flushSync(() => {
        fireEvent.paste(composer, {
          clipboardData: {
            files: [],
            getData: () => 'Many lines of text\n'.repeat(30),
          },
        });
      });
    });
    expect(composer.value).toMatch(/^Before \[Pasted:[a-z]{12}[^\]]*\] after$/);
    expect(composer.querySelector('[data-mark]')?.textContent).toBe('Pasted');
  });

  it('keeps consecutive pastes together before the suffix and preserves authored spaces on removal', () => {
    renderSessionScreen();
    const composer = screen.getByLabelText('Message Vis') as ComposerEditorElement;
    composer.focus();
    fireEvent.input(composer, { target: { value: 'a  b' } });
    composer.setSelectionRange(2, 2);
    for (const body of ['one', 'two']) {
      fireEvent.paste(composer, { clipboardData: { files: [], getData: () => `${body}\n`.repeat(50) } });
      expect(composer.value.slice(composer.selectionStart)).toBe(' b');
    }
    expect(composer.querySelectorAll('[data-mark]')).toHaveLength(2);
    // The label and remove action are adjacent keyboard targets.
    for (const remove of screen.getAllByRole('button', { name: /Remove pasted block/ })) {
      const segment = remove.closest('[data-slot="chip-remove"]');
      expect(segment?.previousElementSibling).toHaveAccessibleName(/Edit pasted block/);
      expect(segment).toHaveClass('mouse:w-(--layout-lg)', 'bg-accent', 'hover:bg-err-surface');
      expect(remove.tabIndex).toBe(0);
      expect(remove.querySelector('svg')).not.toHaveClass('bg-accent');
    }
    // User report: on a phone the × was larger than the icon that leads the chip.
    for (const chip of composer.querySelectorAll('[data-mark]'))
      for (const icon of chip.querySelectorAll('svg'))
        expect(icon.classList.contains('size-(--icon-chip)') || icon.closest('span')!.classList.contains('[&_svg]:size-(--icon-chip)')).toBe(true);
    fireEvent.click(screen.getAllByRole('button', { name: /Remove pasted block/ })[0]);
    expect(composer.value.slice(composer.selectionStart)).toBe(' b');
    fireEvent.click(screen.getByRole('button', { name: /Remove pasted block/ }));
    expect(composer.value).toBe('a  b');
    expect(composer.selectionStart).toBe(2);
  });

  it('edits and removes a collapsed paste from its chip in the composer', async () => {
    await act(async () => {
      renderSessionScreen();
    });
    const composer = screen.getByLabelText('Message Vis') as HTMLTextAreaElement;
    act(() => {
      fireEvent.input(composer, { target: { value: '' } });
      composer.setSelectionRange(0, 0);
      fireEvent.paste(composer, {
        clipboardData: { files: [], getData: () => 'Many lines of text\n'.repeat(30) },
      });
    });
    await waitFor(() => expect(composer.value).toMatch(/^\[Pasted:[a-z]{12}:[^\]]*\]$/));
    const marks = composer.querySelector('[data-mark]') as HTMLElement;
    expect(marks).not.toBeNull();
    expect(marks.contains(screen.getByRole('button', { name: `Edit pasted block` }))).toBe(true);
    fireEvent.click(screen.getByRole('button', { name: `Edit pasted block` }));
    expect(await screen.findByLabelText(`Content of pasted block`)).toBeInTheDocument();
    fireEvent.click(screen.getByRole('button', { name: 'Close paste editor' }));
    fireEvent.click(screen.getByRole('button', { name: `Remove pasted block` }));
    await waitFor(() => expect(composer.value).toBe(''));
  });

  // User report: copying a `[Pasted]` token copied the token, not the pasted text.
  it.each(['copy', 'cut'] as const)('puts the pasted text on the clipboard on %s', async (verb) => {
    await act(async () => {
      renderSessionScreen();
    });
    const composer = screen.getByLabelText('Message Vis') as HTMLTextAreaElement;
    const pasted = 'Many lines of text\n'.repeat(30);
    act(() => {
      flushSync(() => {
        fireEvent.input(composer, { target: { value: 'Before  after' } });
      });
      composer.setSelectionRange(7, 7);
      flushSync(() => {
        fireEvent.paste(composer, { clipboardData: { files: [], getData: () => pasted } });
      });
    });
    const setData = vi.fn();
    act(() => {
      composer.setSelectionRange(0, composer.value.length);
      fireEvent[verb](composer, { clipboardData: { setData } });
    });
    expect(setData).toHaveBeenCalledWith('text/plain', `Before ${pasted} after`);
    expect(composer.value).toBe(verb === 'cut' ? '' : composer.value);
  });

  it('does not replay pending input into the next session', async () => {
    let view: ReturnType<typeof renderSessionScreen>;
    await act(async () => {
      view = renderSessionScreen();
    });
    const composer = screen.getByLabelText('Message Vis') as HTMLTextAreaElement;
    act(() => {
      flushSync(() => {
        fireEvent.input(composer, {
          target: { value: 'Belongs to the previous session' },
        });
      });
      flushSync(() => view.rerenderSession('session-after-pending-input'));
    });
    expect(composer.value).toBe('');
    expect(peekDraftMessage(draftMessageKey('http://gateway.example.com', 's1')).text).toBe(
      'Belongs to the previous session',
    );
  });
});
