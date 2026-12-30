import { VIEW_COMMAND_ICONS } from '@/lib/view';
import {
  AppsIcon,
  CollapseAllIcon,
  CopyIcon,
  ExpandAllIcon,
  FilterIcon,
  ListIcon,
  MoreIcon,
  PencilIcon,
  PlusIcon,
  RefreshIcon,
  SearchIcon,
  SettingsIcon,
  SideBySideIcon,
  SortIcon,
  TrashIcon,
  UnifiedDiffIcon,
  WrapIcon,
} from '@/components/Icons/Icons';

type CommandIconRenderer = (props: { className?: string; isBusy?: boolean }) => React.JSX.Element;
const commandIconRenderers: Readonly<Partial<Record<string, CommandIconRenderer>>> = {
  refresh: RefreshIcon,
  more: MoreIcon,
  plus: PlusIcon,
  search: SearchIcon,
  filter: FilterIcon,
  list: ListIcon,
  grid: AppsIcon,
  columns: SideBySideIcon,
  rows: UnifiedDiffIcon,
  wrap: WrapIcon,
  expand: ExpandAllIcon,
  collapse: CollapseAllIcon,
  copy: CopyIcon,
  edit: PencilIcon,
  trash: TrashIcon,
  sort: SortIcon,
  settings: SettingsIcon,
};

/** Draw only the command icons declared in view.json. */
export const COMMAND_ICONS = Object.fromEntries(VIEW_COMMAND_ICONS.map((name) => {
  const render = commandIconRenderers[name];
  if (!render) throw new Error(`No renderer for command icon: ${name}`);
  return [name, render];
}));
