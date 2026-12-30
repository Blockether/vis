import type { ReactNode } from 'react';
import { Example } from '@/design/Example';
import { iconSize } from '@/lib/ui/classes';
import {
  DiffChangeIcon, FileTypeIcon, ModalityIcon, PluginIcon, ReviewFileIcon, FolderIcon, KeyArrowIcon, PreviewBarIcon, SearchResultIcon, SidebarTabIcon, SlashIcon, VisibilityIcon,
} from './Icons';
import * as icons from './Icons';

export const group = 'Text';

/** These need more than a class, so each stands with its own props below. */
const own = { FileTypeIcon, ModalityIcon, PluginIcon, ReviewFileIcon, FolderIcon, KeyArrowIcon, PreviewBarIcon, SearchResultIcon, SidebarTabIcon, SlashIcon, VisibilityIcon, MARK_NUDGE: '', DiffChangeIcon };
type Plain = Omit<typeof icons, keyof typeof own>;
const plain = Object.entries<Plain[keyof Plain]>(icons as Plain).filter(([name]) => !(name in own));

function Glyph({ name, children }: { name: string; children: ReactNode }) {
  return (
    <span title={name} className="flex min-w-0 items-center gap-(--layout-sm) type-ui text-dialog-hint">
      {children}<span className="truncate">{name.replace(/Icon$/, '')}</span>
    </span>
  );
}

export default function IconsExample() {
  return (
    <Example component="Icons" summary="Every glyph of Companion, by its name.">
      <div className="grid w-full grid-cols-2 gap-(--layout-md) @lg/preview:grid-cols-4">
        <Glyph name="DiffChangeIcon"><DiffChangeIcon kind="modified" className={iconSize.row} /></Glyph>
        <Glyph name="FileTypeIcon"><FileTypeIcon path="README.md" className={iconSize.row} /></Glyph>
        <Glyph name="ReviewFileIcon"><ReviewFileIcon path="index.ts" className={iconSize.row} /></Glyph>
        <Glyph name="ModalityIcon"><ModalityIcon kind="image" className={iconSize.row} /></Glyph>
        <Glyph name="PluginIcon"><PluginIcon name="grid" className={iconSize.row} /></Glyph>
        <Glyph name="FolderIcon"><FolderIcon open={false} /></Glyph>
        <Glyph name="KeyArrowIcon"><KeyArrowIcon direction="up" className={iconSize.row} /></Glyph>
        <Glyph name="PreviewBarIcon"><PreviewBarIcon name="settings" /></Glyph>
        <Glyph name="SearchResultIcon"><SearchResultIcon kind="vis" className={iconSize.row} /></Glyph>
        <Glyph name="SidebarTabIcon"><SidebarTabIcon tab="review" /></Glyph>
        <Glyph name="SlashIcon"><SlashIcon name="/goal" className={iconSize.row} /></Glyph>
        <Glyph name="VisibilityIcon"><VisibilityIcon shown className={iconSize.row} /></Glyph>
        {plain.map(([name, Icon]) => <Glyph key={name} name={name}><Icon className={iconSize.row} /></Glyph>)}
      </div>
    </Example>
  );
}
