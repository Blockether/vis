// @vitest-environment jsdom
import { fireEvent, render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { describe, expect, it, vi } from 'vitest';
import { MediaRecording } from '@/components/MediaRecording/MediaRecording';
import { RecordingPlayer } from '@/components/RecordingPlayer/RecordingPlayer';

// The platform's own `<audio controls>` is another program's widget on this
// app's paper: a grey rounded pill, its own typeface, its own AirPlay and
// overflow buttons, and its own idea of contrast. What a listener uses is a
// button, a scrubber and a clock.
describe('RecordingPlayer', () => {
  it('resolves a source before playing a timed line', async () => {
    const resolveSrc = vi.fn().mockResolvedValue('blob:timed');
    const play = vi.spyOn(HTMLMediaElement.prototype, 'play').mockResolvedValue();
    try {
      const { container } = render(
        <MediaRecording transcriptionSegments={[{ start: 5, end: 9, text: 'a timed line' }]}>
          <RecordingPlayer resolveSrc={resolveSrc} durationMs={30_000} />
        </MediaRecording>,
      );
      const audio = container.querySelector('audio')!;
      expect(audio).not.toHaveAttribute('src');
      await userEvent.click(screen.getByText('TRANSCRIPTION'));
      expect(resolveSrc).not.toHaveBeenCalled();
      await userEvent.click(screen.getByRole('button', { name: 'a timed line' }));
      expect(resolveSrc).toHaveBeenCalledWith(expect.any(AbortSignal));
      expect(audio).toHaveAttribute('src', 'blob:timed');
      expect(audio.currentTime).toBe(5);
      expect(play).toHaveBeenCalledTimes(1);
      expect(screen.getByText('0:05 / 0:30')).toBeVisible();
    } finally {
      play.mockRestore();
    }
  });

  // An hour-long recording is the case that made this necessary, and `61:15` is
  // not a time anybody reads.
  it('clocks a long recording in hours, and flips the one button as it runs', () => {
    const view = render(<RecordingPlayer src="blob:memo" />);
    const audio = view.container.querySelector('audio');
    expect(audio).toBeInTheDocument();
    if (!audio) return;
    Object.defineProperty(audio, 'duration', { value: 3675, configurable: true });

    fireEvent.loadedMetadata(audio);
    expect(screen.getByText('0:00 / 1:01:15')).toBeInTheDocument();

    fireEvent.play(audio);
    expect(screen.getByLabelText('Pause')).toBeInTheDocument();
    fireEvent.pause(audio);
    expect(screen.getByLabelText('Play')).toBeInTheDocument();
  });
});
