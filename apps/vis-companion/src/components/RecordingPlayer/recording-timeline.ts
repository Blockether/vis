import { createContext, type RefObject } from 'react';

/** The player reports the current position to the transcript and starts playback when a line is pressed. */
type RecordingTimeline = {
  /** Where the needle is, in seconds. */
  position: number;
  playFromRef: RefObject<((seconds: number) => void) | null> | null;
  /** The player's report that the needle moved. */
  onPosition: (seconds: number) => void;
};

export const RecordingTimelineContext = createContext<RecordingTimeline>({
  position: 0,
  playFromRef: null,
  onPosition: () => undefined,
});
