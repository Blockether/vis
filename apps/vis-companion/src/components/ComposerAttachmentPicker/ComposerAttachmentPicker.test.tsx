// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { renderSessionScreen, sessionFixture } from '@/scenes/Session/session-screen-harness';
import { ComposerAttachmentPicker } from './ComposerAttachmentPicker';

afterEach(() => { cleanup(); vi.unstubAllGlobals(); });

describe('composer attachment picker', () => {
  it('starts screen capture from the plus menu and closes it', () => {
    vi.stubGlobal('navigator', { mediaDevices: { getDisplayMedia: vi.fn() } });
    const record = vi.fn();
    render(<ComposerAttachmentPicker accept="video/*" disabled={false} isNative
      commands={{ addBrowserFiles: vi.fn(), pickNative: vi.fn(), record, recordVideo: true }} />);
    fireEvent.click(screen.getByRole('button', { name: /Attach a photo/ }));
    expect(screen.getByText('Take a photo')).toBeTruthy();
    expect(screen.getByText('Record video')).toBeTruthy();
    fireEvent.click(screen.getByText('Record screen'));
    expect(record).toHaveBeenCalledWith('screen');
    expect(screen.queryByRole('dialog')).toBeNull();
  });

  it('owns the browser file input and clears it after delivery', () => {
    const addBrowserFiles = vi.fn();
    const commands = { addBrowserFiles, pickNative: vi.fn() };
    const { container } = render(
      <ComposerAttachmentPicker
        accept="image/*,video/*"
        disabled={false}
        commands={commands}
        isNative={false}
      />,
    );
    const input = container.querySelector('input[type="file"]') as HTMLInputElement;
    const file = new File(['bytes'], 'release.txt', { type: 'text/plain' });

    fireEvent.change(input, { target: { files: [file] } });

    expect(addBrowserFiles).toHaveBeenCalledWith([file]);
    expect(input.value).toBe('');
    expect(screen.queryByRole('dialog', { name: 'Attach' })).toBeNull();
  });
});

// The composer is the Markdown editor. A second one, for a file of its own, confused people.
it('opens the file chooser at once when the browser has nothing else to offer', async () => {
  renderSessionScreen();
  const button = await screen.findByRole('button', { name: /Choose photos/ });
  const chooser = vi.spyOn(screen.getByLabelText<HTMLInputElement>('Choose attachment files'), 'click');
  fireEvent.click(button);
  expect(chooser).toHaveBeenCalledTimes(1);
  expect(screen.queryByRole('dialog', { name: 'Attach' })).toBeNull();
});

it('does not open the picker in an archived session', async () => {
  renderSessionScreen({ session: sessionFixture({ archived_at: 123 }) });
  await screen.findByText(/Unarchive/);
  const picker = screen.queryByRole('button', { name: /Choose photos/ });
  expect(picker === null || picker.hasAttribute('disabled')).toBe(true);
});
