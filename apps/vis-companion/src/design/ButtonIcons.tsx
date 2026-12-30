import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Checkbox } from '@/components/Checkbox/Checkbox';
import * as icons from '@/components/Icons/Icons';
import { Popover, PopoverContent } from '@/components/Popover/Popover';
import { SearchInput } from '@/components/SearchInput/SearchInput';
import { menuPosition, type MenuPosition } from '@/lib/anchored-menu';
import { iconSize } from '@/lib/ui/classes';
import { PANEL_SIZES } from '@/lib/ui/menu-sizes';

// Give context-dependent marks a concrete example in the picker.
const { MARK_NUDGE: _baseline, ...marks } = icons;
const choices = {
  ...marks,
  DiffChangeIcon: () => <icons.DiffChangeIcon kind="modified" />,
  FolderIcon: () => <icons.FolderIcon open={false} />,
  FileTypeIcon: () => <icons.FileTypeIcon path="README.md" />,
  ReviewFileIcon: () => <icons.ReviewFileIcon path="index.ts" />,
  KeyArrowIcon: () => <icons.KeyArrowIcon direction="up" />,
  ModalityIcon: () => <icons.ModalityIcon kind="image" />,
  PluginIcon: () => <icons.PluginIcon name="grid" />,
  PreviewBarIcon: () => <icons.PreviewBarIcon name="settings" />,
  SearchResultIcon: () => <icons.SearchResultIcon kind="vis" />,
  SidebarTabIcon: () => <icons.SidebarTabIcon tab="review" />,
  SlashIcon: () => <icons.SlashIcon name="/goal" className={iconSize.row} />,
  VisibilityIcon: () => <icons.VisibilityIcon shown />,
};
type Name = keyof typeof choices;
const options = (Object.keys(choices) as Name[]).sort().map(name => ({
  name, label: name.replace(/Icon$/, '').replace(/([a-z])([A-Z])/g, '$1 $2'),
}));

export type IconChoice = { enabled: boolean; name: Name };

export function ButtonGlyph({ name }: { name: Name }) {
  const Glyph = choices[name];
  return <span aria-hidden="true" className="inline-flex shrink-0 [&_svg]:size-(--icon-mark)"><Glyph className={iconSize.mark} /></span>;
}

export function IconPicker({ variant, side, value, change }: {
  variant: string;
  side: 'left' | 'right';
  value: IconChoice;
  change: (choice: IconChoice) => void;
}) {
  const [at, setAt] = useState<MenuPosition | null>(null);
  const [query, setQuery] = useState('');
  const title = 'Choose ' + side + ' icon';
  const filter = query.toLowerCase().replace(/\s/g, '');
  return (
    <div className="flex items-center gap-(--layout-sm)">
      <Checkbox variant="bare" aria-label={variant + ' ' + side + ' icon'} checked={value.enabled}
        onCheckedChange={enabled => change({ ...value, enabled })}>{side === 'left' ? 'Left' : 'Right'}</Checkbox>
      <Button variant="plain" aria-label={title + ' for ' + variant} aria-haspopup="dialog" aria-expanded={!!at}
        title={value.name.replace(/Icon$/, '')} className="app-focus-ring inline-flex h-(--height-md) items-center justify-center gap-(--layout-xs) border border-field-edge bg-input px-(--layout-sm) text-white hover:border-accent-edge"
        onClick={event => {
          setQuery('');
          setAt(menuPosition(event.currentTarget.getBoundingClientRect(), PANEL_SIZES.browse.width));
        }}>
        <ButtonGlyph name={value.name} /><icons.DropdownChevronIcon className={iconSize.mark} />
      </Button>
      <Popover open={!!at} onOpenChange={() => setAt(null)}>
        {at && <PopoverContent at={at} label={title} size="browse">
          <SearchInput aria-label="Find icon" placeholder="Find icon" value={query} onClear={() => setQuery('')}
            onChange={event => setQuery(event.target.value)} />
          <div className="grid max-h-72 min-h-0 grid-cols-2 overflow-y-auto p-(--layout-xs)">
            {options.filter(({ name }) => name.slice(0, -4).toLowerCase().includes(filter)).map(({ name, label }) => (
              <Button key={name} variant="plain" nativeClick aria-pressed={name === value.name} title={label}
                className="app-focus-ring flex min-h-(--layout-touch-target) min-w-0 items-center gap-(--layout-sm) px-(--layout-sm) text-left type-ui hover:bg-hover aria-pressed:bg-accent aria-pressed:text-accent-foreground mouse:min-h-(--height-md)"
                onClick={() => { change({ name, enabled: true }); setAt(null); }}>
                <ButtonGlyph name={name} /><span className="truncate">{label}</span>
              </Button>
            ))}
            <span className="col-span-2 hidden p-(--layout-sm) text-dialog-hint type-ui only:block">No matching icons</span>
          </div>
        </PopoverContent>}
      </Popover>
    </div>
  );
}
