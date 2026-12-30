import { CircleAlertIcon, CircleCheckIcon, CircleDashedIcon, CircleDotIcon, CircleXIcon } from '@/components/Icons/Icons';
import { MARK_INK } from '@/lib/view-ink';
import type { ViewTone } from '@/lib/wire.generated';

/**
 * The tone, as a SHAPE. One ring with five interiors says WHICH state, and the
 * colour agrees: colour alone is not a state for the readers who cannot separate
 * green from the amber beside it.
 *
 * Each row that holds the mark centres it on the line. Do not add `MARK_NUDGE`: it
 * moves a centred mark 2px under the caps.
 */
const TONE_MARK: Record<ViewTone, typeof CircleDotIcon> = {
  idle: CircleDashedIcon,
  running: CircleDotIcon,
  ok: CircleCheckIcon,
  warn: CircleAlertIcon,
  error: CircleXIcon,
};

export function ToneMark({ tone, className = 'size-(--icon-mark)' }: { tone: ViewTone; className?: string }) {
  const Drawn = TONE_MARK[tone];
  return <Drawn className={`${className} shrink-0 ${MARK_INK[tone]}`} />;
}

/**
 * A mark ON ITS LINE. The box is one line tall in the type of the words beside it,
 * and the mark is centred in it. The mark then stands on the first line of those
 * words, however they wrap and whatever size the mark is. A padding guessed for one
 * size put the marks of a step rail below the labels they belong to.
 */
export function LineMark({
  tone,
  className = 'size-(--icon-mark)',
  boxClassName = '',
}: {
  tone: ViewTone;
  className?: string;
  boxClassName?: string;
}) {
  const Drawn = TONE_MARK[tone];
  return (
    <span className={`flex h-[1lh] shrink-0 items-center ${boxClassName}`}>
      <Drawn className={`${className} ${MARK_INK[tone]}`} />
    </span>
  );
}
