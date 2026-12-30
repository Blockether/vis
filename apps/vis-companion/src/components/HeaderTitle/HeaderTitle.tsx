import { type ReactNode } from 'react';
import { LIST_MARK } from '@/lib/ui/navigator-style';
import { EditableName } from '@/components/EditableName/EditableName';

const HEADER_TYPE = 'type-navigation-title';

/**
 * The leading half of a header that only NAMES its section: an optional mark, then the
 * name, and under the name whatever qualifies it. It takes the width the trailing
 * cluster leaves and no more, and it spends that width on one thing at a time.
 */
export function HeaderTitle({
  mark,
  name,
  qualifier,
  qualifierTitle,
  onRename,
  renameLabel,
}: {
  mark?: ReactNode;
  name: ReactNode;
  /**
   * Makes the NAME itself the rename control: press it, type, Enter saves and
   * Escape puts it back. A machine's name is the one thing on this band a human
   * owns, and sending them into a settings screen to change a word is a trip.
   */
  onRename?: (name: string) => void;
  /** What the pressable name is called to a screen reader. */
  renameLabel?: string;
  /**
   * What the name alone cannot settle — the path behind a project's folder name,
   * the address behind a machine's label. It rides UNDER the name, never beside it.
   *
   * Beside the name it was the half that lost: the header's trailing cluster takes
   * its width first, so a qualifier shared what was left of ONE line with the name
   * and truncated mid-token — `~/vis/apps/vis-c…` on a 390px phone, and the name
   * itself capped at 60% of that remainder to make room. The two say different
   * things, so they are two lines: the name reads first, the path reads whole
   * under it, and neither is rationed against the other. Rendered nothing when a
   * machine has no label of its own, because then the address IS the name and
   * printing it twice is not a hierarchy.
   */
  qualifier?: ReactNode;
  qualifierTitle?: string;
}) {
  return (
    // The glyph centres against the STACK (`items-center`), which is the whole block
    // it marks — a fold owns both lines of the name it folds. Baseline-aligning the
    // mark alongside them drops a 10px block below the ink it belongs to.
    <span className="flex min-w-0 flex-1 items-center gap-(--layout-gap) overflow-hidden pl-(--layout-gutter)">
      {/* The column is RESERVED, marked or not: the machine header wears a hue
          block here and the project header below it wears nothing, and a column
          that only exists when it is filled put the machine's name at x=36 and
          the project's at x=14 on a 390px iPhone — the deeper row starting
          further left, which is hierarchy read backwards. */}
      <span className={LIST_MARK}>{mark}</span>
      {/* The column takes exactly what the trailing cluster leaves. `items-start` keeps
          each line as wide as its own ink and no wider, while `max-w-[100%]` caps that
          ink at the column so both lines truncate before the controls. */}
      <span className="flex min-w-0 flex-1 flex-col items-start overflow-hidden">
        {onRename ? (
          <EditableName
            face={`max-w-[100%] min-w-0 truncate bg-transparent p-0 emphasis-strong text-white ${HEADER_TYPE}`}
            label={renameLabel ?? 'Rename'}
            value={typeof name === 'string' ? name : ''}
            onCommit={onRename}
          />
        ) : (
          <span className={`max-w-[100%] min-w-0 truncate emphasis-strong text-white ${HEADER_TYPE}`}>
            {name}
          </span>
        )}
        {qualifier && (
          <span
            className="max-w-[100%] min-w-0 truncate face-app type-compact-control text-dialog-hint"
            title={qualifierTitle}
          >
            {qualifier}
          </span>
        )}
      </span>
    </span>
  );
}
