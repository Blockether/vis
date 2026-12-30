// @vitest-environment jsdom
import { fireEvent, render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { describe, expect, it } from 'vitest';
import { MediaRecording } from '@/components/MediaRecording/MediaRecording';
import { RecordingPlayer } from '@/components/RecordingPlayer/RecordingPlayer';

// A recording is the one artifact with nothing to paint. Given the plate it
// would reserve a 4:3 box around silence and caption it like a picture that
// failed to decode.
describe('MediaRecording', () => {
  // Regression: the speech engine timestamps every token it decodes, and the row
  // threw the timings away — the words stood still while the audio moved, and the
  // only way back to a sentence was dragging the scrubber until it turned up.
  it('follows the player through timed lines and seeks to the one pressed', async () => {
    const { container } = render(
      <MediaRecording
        name="memo.m4a"
        transcription="buy milk and call back"
        transcriptionSegments={[
          { start: 0, end: 2, text: 'buy milk' },
          { start: 2, end: 4, text: 'and call back' },
        ]}
      >
        <RecordingPlayer src="blob:memo" />
      </MediaRecording>,
    );
    await userEvent.click(screen.getByText('TRANSCRIPTION'));
    const first = screen.getByRole('button', { name: 'buy milk' });
    const second = screen.getByRole('button', { name: 'and call back' });
    expect(first).toHaveAttribute('aria-current', 'true');

    const audio = container.querySelector('audio');
    if (audio) {
      audio.currentTime = 2.5;
      fireEvent.timeUpdate(audio);
    }
    expect(second).toHaveAttribute('aria-current', 'true');
    expect(first).not.toHaveAttribute('aria-current');

    await userEvent.click(second);
    expect(audio?.currentTime).toBe(2);
  });
});
