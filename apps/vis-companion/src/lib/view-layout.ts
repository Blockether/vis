import viewSchema from '../../../../contract/schema/view.json';
import type { ViewFlexLayout } from './view';
import type { ViewGap, ViewSize } from './wire.generated';

export const LAYOUT_GAP: Record<ViewGap, string> = {
  none: '0px', xs: 'var(--layout-xs)', sm: 'var(--layout-sm)', md: 'var(--layout-lg)', lg: 'var(--layout-xxl)',
};

export const GRID_TRACK: Record<ViewSize, string> = { xs: '10rem', sm: '14rem', md: '18rem', lg: '24rem' };

export const GRID_COLUMN_LIMIT = Math.max(...viewSchema.$defs.component.oneOf.flatMap(({ properties }) => {
  const maximum = properties?.type?.const === 'grid' ? properties.columns?.maximum : undefined;
  return typeof maximum === 'number' ? [maximum] : [];
}));

export function viewFlexChildClass(direction: ViewFlexLayout['direction'] | undefined, type: string, isGrowing?: boolean) {
  if (direction !== 'row') return 'min-w-0';
  if (['button', 'toggle', 'menu', 'badge', 'status'].includes(type)) {
    return `${isGrowing ? 'grow ' : ''}min-w-max shrink-0 whitespace-nowrap`;
  }
  if (isGrowing) return 'min-w-0 flex-1';
  if (['plaintext', 'password', 'multiline', 'number'].includes(type)) return 'min-w-0';
  return 'max-w-full shrink-0';
}
