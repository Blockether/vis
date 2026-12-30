import { LoadingIcon, NewSessionIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { LIST_MARK } from '@/lib/ui/navigator-style';

/**
 * START A SESSION, the first row of the list, as in every chat sidebar. A thumb finds
 * it without opening a menu. It starts in the project that moved last.
 */
export function NewSessionRow({
  where,
  isBusy = false,
  disabled = false,
  onPress,
}: {
  /** The project it starts in, said in its tooltip. */
  where: string | null;
  isBusy?: boolean;
  disabled?: boolean;
  onPress: () => void;
}) {
  return (
    <Button
      variant="plain"
      nativeClick
      type="button"
      disabled={disabled || isBusy}
      aria-busy={isBusy || undefined}
      title={where ? `New session in ${where}` : 'New session'}
      onClick={onPress}
      className="flex session-row-height w-full items-center gap-(--layout-gap) bg-panel px-(--layout-gutter) text-left type-navigation-copy emphasis-label text-white active:bg-hover disabled:opacity-(--disabled-action-opacity) mouse:hover:bg-hover"
    >
      <span className={LIST_MARK}>
        {isBusy ? <LoadingIcon className="size-(--icon-row)" /> : <NewSessionIcon className="size-(--icon-row)" />}
      </span>
      New session
    </Button>
  );
}
