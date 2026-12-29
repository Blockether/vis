/** The shared lifecycle envelope for every operator-facing View. */

import viewSchema from '../../../../contract/schema/view.json';
import type { EventOf, SseEvent } from './types';
import type { Unchecked } from './unchecked';
import type { ViewAppIcon, ViewCommandIcon, ViewComponent, ViewOperatorAction } from './wire.generated';

export const VIEW_OPEN_EVENT = 'view.open';
export const VIEW_PATCH_EVENT = 'view.patch';
export const VIEW_CLOSE_EVENT = 'view.close';

/** The three events of a View. */
export type ViewEvent = EventOf<'view.open' | 'view.patch' | 'view.close'>;
export type LiveViewEvent = Extract<ViewEvent, { kind: 'live' }>;
export type InputViewEvent = Extract<ViewEvent, { kind: 'input' }>;

/** The component of the contract with the type `T`. */
export type ViewComponentOf<T extends ViewComponent['type']> = Extract<ViewComponent, { type: T }>;

export type ViewFlexLayout = Pick<
  ViewComponentOf<'flex'>,
  'direction' | 'is_wrapping' | 'gap' | 'align' | 'justify'
>;

export type ViewGridLayout = Pick<ViewComponentOf<'grid'>, 'columns' | 'min_width' | 'gap'>;

export const VIEW_CONTAINERS = ['flex', 'grid', 'section', 'collapsible', 'dialog'] as const;
export type ViewContainerType = (typeof VIEW_CONTAINERS)[number];
export function isViewContainerType(type: string): type is ViewContainerType {
  return (VIEW_CONTAINERS as readonly string[]).includes(type);
}

function readEnum<T extends string>(schema: { enum: string[]; default: string }, raw: unknown): T {
  return (schema.enum as readonly unknown[]).includes(raw) ? raw as T : schema.default as T;
}

/** The schema of the component `type` in view.json. */
export function componentSchema(type: ViewComponent['type']) {
  const branch = viewSchema.$defs.component.oneOf.find((one) => one.properties.type.const === type);
  if (!branch) throw new Error(`view.json has no ${type} component`);
  return branch;
}

const gridColumns = componentSchema('grid').properties.columns;
const { minimum, maximum } = gridColumns ?? {};
if (minimum === undefined || maximum === undefined) throw new Error('The view schema needs grid column limits.');
const GRID_COLUMNS = { minimum, maximum };

export function viewFlexLayout(raw: Unchecked<ViewFlexLayout>): ViewFlexLayout {
  return {
    direction: readEnum(viewSchema.$defs.flex_direction, raw.direction),
    ...(raw.is_wrapping === true ? { is_wrapping: true } : {}),
    gap: readEnum(viewSchema.$defs.gap, raw.gap),
    align: readEnum(viewSchema.$defs.flex_align, raw.align),
    justify: readEnum(viewSchema.$defs.flex_justify, raw.justify),
  };
}

export function viewGridLayout(raw: Unchecked<ViewGridLayout>): ViewGridLayout {
  const columns = raw.columns;
  return {
    ...(typeof columns === 'number' && Number.isInteger(columns) &&
      columns >= GRID_COLUMNS.minimum && columns <= GRID_COLUMNS.maximum ? { columns } : {}),
    min_width: readEnum(viewSchema.$defs.size, raw.min_width),
    gap: readEnum(viewSchema.$defs.gap, raw.gap),
  };
}

export type ViewButtonVariant = NonNullable<ViewComponentOf<'button'>['variant']>;
const buttonVariant = componentSchema('button').properties.variant;
if (!buttonVariant?.enum || !buttonVariant.default) throw new Error('The view schema needs the variants of a button.');
const BUTTON_VARIANT = { enum: buttonVariant.enum, default: buttonVariant.default };
/** The rank of a button (`variant` of the button component in view.json). CLOSED. */
export const VIEW_BUTTON_VARIANTS = BUTTON_VARIANT.enum as readonly ViewButtonVariant[];

/** Read a button variant; an absent or unknown one is the schema default. */
export function viewButtonVariant(raw: unknown): ViewButtonVariant {
  return readEnum(BUTTON_VARIANT, raw);
}

const APP_ICONS = viewSchema.$defs.app_icon.enum as readonly ViewAppIcon[];
export function isAppIcon(raw: unknown): raw is ViewAppIcon {
  return (APP_ICONS as readonly unknown[]).includes(raw);
}
export function appIconName(raw: unknown): ViewAppIcon {
  return isAppIcon(raw) ? raw : (viewSchema.$defs.app_icon.default as ViewAppIcon);
}

/** The command icon vocabulary comes from view.json. */
export const VIEW_COMMAND_ICONS: readonly string[] = viewSchema.$defs.command_icon.enum;

function isCommandIcon(raw: unknown): raw is ViewCommandIcon {
  return typeof raw === 'string' && VIEW_COMMAND_ICONS.includes(raw);
}

/** Read a command icon; an absent or unknown one is no icon. */
export function viewCommandIcon(raw: unknown): { icon?: ViewCommandIcon } {
  return isCommandIcon(raw) ? { icon: raw } : {};
}

/** The named keys that an app can bind (`shortcut_key` in view.json). CLOSED. */
export const VIEW_SHORTCUT_NAMED_KEYS: readonly string[] =
  viewSchema.$defs.shortcut_key.oneOf.flatMap((branch) => branch.enum ?? []);
/** The most shortcuts that one app binds (view.json). */
export const VIEW_SHORTCUTS_MAX = viewSchema.$defs.live_view.properties.shortcuts.maxItems;
/** The longest legend label of a shortcut (view.json). */
export const VIEW_SHORTCUT_LABEL_MAX = viewSchema.$defs.shortcut.properties.label.maxLength;
/** The longest note that an app or an HTML page gives the model (view.json). */
export const VIEW_AGENT_NOTE_MAX = viewSchema.$defs.live_view.properties.agent_note.maxLength;

/** The move of one table row or one `each` item. */
export type ViewReorderAction = Extract<ViewOperatorAction, { action: 'reorder' }>;

/** True for the open, the patch and the close of a View of each kind. */
export function isViewEvent(event: SseEvent): event is ViewEvent {
  return event.type === VIEW_OPEN_EVENT || event.type === VIEW_PATCH_EVENT || event.type === VIEW_CLOSE_EVENT;
}
