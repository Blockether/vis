import type { AppActionResult } from '@/lib/app-actions';
import type { ViewAnchor } from '@/lib/wire.generated';

/** What an app gives its review nodes. Absent, the nodes are read only. */
export interface AppNodeActions {
  /**
   * Save the draft of one thread, or start a thread on `anchor` or on the canvas
   * item `itemId`. The next message of the session adds each saved draft. A null
   * body removes the draft.
   */
  draft: (
    nodeId: string,
    target: { threadId?: string; anchor?: ViewAnchor; itemId?: string; body: string | null },
    baseSeq?: number,
  ) => Promise<AppActionResult>;
  /** A local draft needs an explicit action to move it to the composer. */
  draftLabel?: (id: string) => string;
  /** The version of the draft shown by the app. */
  baseSeq?: number;
  /** The app is closed or its owner is not connected: show, do not act. */
  isReadOnly: boolean;
}
