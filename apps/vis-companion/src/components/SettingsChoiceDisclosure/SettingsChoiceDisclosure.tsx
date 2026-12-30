import { ChevronIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { iconControlClass } from '@/lib/ui/classes';
import { ItemChoiceCell } from '@/components/Item/Item';
import { Text } from '@/components/Text/Text';
import { cn } from '@/lib/utils';

const SETTINGS_CHOICE_DISCLOSURE_CLASS =
  `min-h-(--layout-row) grid w-full place-items-center transition-colors motion-reduce:transition-none`;

/** A compact engine row. Without selection, the whole row opens its actions. */
export function SettingsChoiceDisclosure({
  title,
  sub,
  isSelected = false,
  isOpen,
  controls,
  onSelect,
  onToggle,
}: {
  title: string;
  sub: string;
  isSelected?: boolean;
  isOpen: boolean;
  controls: string;
  onSelect?: () => void;
  onToggle: () => void;
}) {
  if (!onSelect) {
    return (
      <Button
        variant="plain"
        nativeClick
        aria-label={`${title} ${sub}`}
        aria-expanded={isOpen}
        aria-controls={controls}
        onClick={onToggle}
        className="grid w-full min-w-0 grid-cols-[minmax(0,1fr)_2.5rem] text-left text-white enabled:hover:text-accent-ink focus-visible:outline-none focus-visible:ring-(length:--focus-width) focus-visible:ring-inset focus-visible:ring-accent-edge sm:grid-cols-[minmax(0,1fr)_3rem]"
      >
        <span className="flex min-w-0 items-center gap-(--layout-gap) px-(--layout-gutter)">
          <Text variant="option" ink="inherit" className="min-w-0 truncate">{title}</Text>
          <Text variant="setting-value" className="ml-auto min-w-0 truncate" aria-live="polite">{sub}</Text>
        </span>
        <span className={cn(SETTINGS_CHOICE_DISCLOSURE_CLASS, 'text-dialog-hint')}>
          <ChevronIcon open={isOpen} className="mx-(--layout-pixel) size-(--icon-row) shrink-0" />
        </span>
      </Button>
    );
  }
  return (
    <div className="grid grid-cols-[minmax(0,1fr)_2.5rem] sm:grid-cols-[minmax(0,1fr)_3rem]">
      <ItemChoiceCell
        title={title}
        sub={sub}
        aria-label={`${title} ${sub}`}
        selected={isSelected}
        isLeaf
        showSelectionMark={false}
        onClick={onSelect}
      />
      <Button
        variant="plain"
        nativeClick
        aria-label={`Settings for ${title}`}
        aria-expanded={isOpen}
        aria-controls={controls}
        onClick={onToggle}
        className={cn(
          iconControlClass,
          SETTINGS_CHOICE_DISCLOSURE_CLASS,
          isSelected ? 'text-accent-ink enabled:hover:text-white' : 'text-dialog-hint enabled:hover:text-accent-ink',
        )}
      >
        <ChevronIcon open={isOpen} className="mx-(--layout-pixel) size-(--icon-action) shrink-0" />
      </Button>
    </div>
  );
}
