import { type ReactNode } from 'react';
import { useClock } from '@/lib/clock';
import { shortAge } from '@/lib/fleet';
import { FolderPlusIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { cn } from '@/lib/utils';

// The strip clips the tab, so put the focus outline inside its frame.
const MACHINE_TAB_CLASS =
  "relative inline-flex session-row-height shrink-0 items-center gap-(--layout-compact) rounded-none px-(--layout-sm) first:pl-0 face-app type-navigation-copy transition-colors after:absolute after:inset-x-0 after:-inset-y-1.5 after:content-[''] focus-visible:outline-(length:--focus-width) focus-visible:-outline-offset-1 motion-reduce:transition-none mouse:after:content-none";

/**
 * Separate machines more strongly than projects. Project groups use a compact gap
 * and a heading rule; machines retain their larger, unpainted break.
 */
export function MachineGap() {
  return <div aria-hidden="true" className="h-8" />;
}

/**
 * A flat tab strip of machine identities, one tab for each machine. Overflow scrolls.
 * It has no track or fill: a frame inside a tinted track read as a shadow.
 */
export function MachineSwitcher({ children }: { children: ReactNode }) {
  return (
    // The strip scrolls, so it clips: its own 6px of room keeps the 44px hit area inside.
    <div className="-my-(--layout-compact) flex min-w-0 shrink items-center gap-(--layout-compact) overflow-x-auto py-(--layout-compact)">
      {children}
    </div>
  );
}

/** How often a machine tab moves its age on, so "now" turns into "1 min" by itself. */
const MACHINE_AGE_TICK_MS = 30_000;

/**
 * The chosen machine has bold ink and a green mark; the others use muted ink and a grey mark.
 * Yellow means news only: a square counts the conversations with unread answers, full amber
 * on the chosen machine and pale on the others. The age of the newest activity is in the
 * tooltip and the description, not on the tab. A machine known down becomes a retry action
 * with no pressed state, count or age.
 */
export function MachineTab({
  isOn,
  unread = 0,
  lastActivityAt,
  isDown,
  note,
  isNoteError,
  label,
  title,
  onClick,
  children,
}: {
  isOn: boolean;
  /** Conversations on this machine with an answer nobody has read. */
  unread?: number;
  /** When this machine last moved (epoch ms), told in the tooltip; absent tells no time. */
  lastActivityAt?: number | null;
  /** Not answering: retry instead of selecting; an error-toned name replaces the removed mark. */
  isDown?: boolean;
  /**
   * What this machine is doing, beside its name: connecting, reconnecting after a press,
   * or the failure that press came back with. It is the ONLY place a touch device can
   * read that — `title` is a pointer affordance and does not exist under a finger.
   */
  note?: string | null;
  /** That word is a FAILURE: error ink, because a quiet failure reads as chrome. */
  isNoteError?: boolean;
  /** The verb's accessible name, when the press is no longer "show me this machine". */
  label?: string;
  title?: string;
  onClick: () => void;
  children: ReactNode;
}) {
  const { hasUnread, ageSentence } = useMachineActivity({ isDown, unread, note, lastActivityAt });
  return (
    <Button
      variant="plain"
      nativeClick
      // Keep the frame width when the tab gains a fill. Use error ink for the reconnect action and its outline.
      className={cn(
        MACHINE_TAB_CLASS,
        'emphasis-label',
        // The status mark is a pseudo-element, so the name stays the tab's first child.
        "before:size-(--status-mark-size) before:shrink-0 before:content-['']",
        isDown
          ? 'before:bg-err text-err-ink focus-visible:outline-err-ink'
          : isOn
            ? 'before:bg-ok text-white focus-visible:outline-white'
            : 'before:bg-machine-tab-mark text-muted hover:bg-machine-tab-hover hover:text-white focus-visible:outline-white',
      )}
      type="button"
      aria-pressed={isDown ? undefined : isOn}
      aria-label={label}
      title={title ?? ageSentence}
      // The age is a description, so the tab keeps its name while the clock moves.
      aria-description={ageSentence}
      // The tile answers its own press, so it is the live region: `Reconnecting…`
      // and what came back are read out where the finger already is.
      aria-live={isDown ? 'polite' : undefined}
      onClick={onClick}
    >
      {children}
      {hasUnread && (
        <span
          aria-hidden="true"
          className={cn(
            'inline-flex h-4 min-w-4 items-center justify-center px-(--layout-xs) type-navigation-caption emphasis-heading',
            isOn ? 'bg-accent text-accent-foreground' : 'bg-machine-tab-news text-white',
          )}
        >
          {unread}
        </span>
      )}
      {hasUnread && <span className="sr-only">{unread} unread</span>}
      {note && <span className={isNoteError ? 'text-err' : 'opacity-(--hover-opacity)'}>{note}</span>}
    </Button>
  );
}

/**
 * ADD A PROJECT to one machine, from the strip that names that machine.
 *
 * It opens that machine's folder browser (`ProjectFolderSheet`) straight away. There is
 * no inventory behind it: each project's own menu renames it, moves it to another
 * folder or deletes it, so the list itself is the inventory.
 *
 * It names the machine for assistive technology and anchors the
 * sheet without changing the measured box on press.
 */
export function MachineProjectsButton({
  machine,
  onPress,
}: {
  machine: string;
  onPress: (anchor: HTMLElement) => void;
}) {
  const label = `New project on ${machine}`;
  const title = `New project on ${machine} — choose its folder`;
  return (
    <Button
      size="icon"
      variant="ghost"
      aria-label={label}
      title={title}
      onClick={(event) => onPress(event.currentTarget)}
    >
      <FolderPlusIcon className="size-(--icon-action)" />
    </Button>
  );
}

function useMachineActivity({ isDown, unread, note, lastActivityAt }: {
  isDown: boolean | undefined;
  unread: number;
  note: string | null | undefined;
  lastActivityAt: number | null | undefined;
}) {
  const hasUnread = !isDown && unread > 0;
  const isAgeShown = !isDown && !note && lastActivityAt != null;
  const now = useClock(isAgeShown, MACHINE_AGE_TICK_MS);
  const age = isAgeShown && lastActivityAt != null ? shortAge(lastActivityAt, now) : null;
  const ageSentence = age ? (age === 'now' ? 'Active now' : `Last activity ${age} ago`) : undefined;
  return { hasUnread, ageSentence };
}
