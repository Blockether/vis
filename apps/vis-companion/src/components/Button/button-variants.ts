import { cva, type VariantProps } from 'class-variance-authority';

import { BAND_EDGE_CLASS, iconControlClass, textControlWidth } from '@/lib/ui/classes';
import { inlineChip } from '@/lib/ui/inline-chip-variants';

export const textFaces = ['default', 'outline', 'cancel', 'ghost', 'destructive', 'remove', 'overlay'] as const;
export const textSizes = ['default', 'sm', 'panel', 'inline'] as const;
export const iconSizes = ['icon', 'icon-roomy', 'icon-band'] as const;
const composerVariants = ['composer', 'composer-starting', 'composer-recording', 'composer-send', 'composer-stop'] as const;

const dimmed = 'disabled:border-edge disabled:bg-panel-2 disabled:text-muted';
// Extend the box inside the 1px border to a 44px touch target.
const textReach =
  'relative after:absolute after:inset-x-0 after:-top-[7px] after:-bottom-[7px] after:content-[""] mouse:after:content-none';
const textBox =
  'border py-(--layout-button-padding) emphasis-strong transition-[background-color,border-color,color,opacity] focus-visible:outline-none focus-visible:ring-(length:--focus-width) focus-visible:ring-accent-edge disabled:opacity-100 motion-reduce:transition-none';
const colorTransition = 'transition-colors motion-reduce:transition-none';
const focusRing = 'focus-visible:outline-none focus-visible:ring-(length:--focus-width) focus-visible:ring-accent-edge';
// House rule: an icon control has no box. It is its glyph; ink, not fill, shows hover, and
// the row's gap spaces it. The invisible reach keeps a 44px touch target.
const iconBox =
  'grid size-auto shrink-0 place-items-center self-center p-0 after:absolute after:left-1/2 after:top-1/2 after:size-(--layout-touch-target) after:-translate-x-1/2 after:-translate-y-1/2 after:content-[""]';
const metaBox =
  'relative inline-flex min-h-(--layout-control-height) min-w-(--layout-control-width) items-center gap-(--layout-xs) py-(--layout-xs) text-left face-app type-control-caption emphasis-heading casing-heading spacing-default after:absolute after:inset-x-0 after:-top-1.5 after:-bottom-1.5 after:content-[""] enabled:hover:text-accent-ink focus-visible:text-accent-ink focus-visible:outline-none focus-visible:ring-(length:--focus-width) focus-visible:ring-inset focus-visible:ring-accent-edge mouse:min-h-(--layout-control-height) mouse:min-w-(--layout-control-width) mouse:after:content-none';
const linkBox = 'min-w-0 text-left face-app focus-visible:outline-none focus-visible:ring-(length:--focus-width) focus-visible:ring-inset focus-visible:ring-accent-edge';
const proseLink = 'px-(--layout-xs) text-dialog-foreground enabled:hover:text-accent-ink focus-visible:bg-hover';
const inlineLink =
  'relative select-none whitespace-nowrap after:absolute after:inset-x-0 after:-inset-y-3.5 after:content-[""] enabled:hover:underline focus-visible:underline mouse:after:content-none';
const bandBox =
  'grid shrink-0 place-items-center self-stretch whitespace-nowrap face-app type-action-key emphasis-strong focus-visible:outline-none focus-visible:ring-(length:--focus-width) focus-visible:ring-inset focus-visible:ring-accent-edge disabled:opacity-(--disabled-action-opacity)';
const teamFocus = 'rounded-none focus-visible:outline-none focus-visible:ring-(length:--focus-thin-width) focus-visible:ring-inset focus-visible:ring-accent-edge';

// Button and IconButton: primary → default, secondary → outline, quiet → ghost,
// danger → destructive. Remove and overlay keep their names.
// TextButton → link (token, band and tally have their own variants).
// MetaButton → meta or meta-picker. ComposerButton tones → composer and composer-*.
// SurfaceButton → surface. BandButton → band or band-primary. IconLink → external-link.
// ExecutionAction → execution. CloseButton, SidebarToggle and LoadMore use their own faces.
// Text and meta compact → sm. Icon compact → icon, default → icon-roomy, band → icon-band.
export const buttonVariants = cva('', {
  variants: {
    variant: {
      plain: '',
      chip: [focusRing, 'inline-flex items-center gap-(--layout-xs) enabled:hover:underline disabled:opacity-(--disabled-action-opacity)'],
      default: '',
      outline: '',
      cancel: '',
      ghost: '',
      destructive: '',
      remove: '',
      overlay: '',
      meta: 'text-dialog-hint',
      'meta-picker':
        'text-dialog-hint-key underline decoration-edge decoration-1 underline-offset-4 enabled:hover:decoration-accent',
      link: proseLink,
      'link-token': [proseLink, 'truncate underline decoration-dotted underline-offset-2'],
      // Band and tally links take the ink of their row. Reach keeps the row at its own height.
      'link-band': [inlineLink, 'emphasis-strong casing-heading spacing-band text-current disabled:opacity-(--disabled-action-opacity)'],
      'link-tally': inlineLink,
      composer: 'text-dialog-hint enabled:hover:text-dialog-hint-key disabled:text-muted',
      'composer-starting': 'animate-pulse text-dialog-hint disabled:text-muted motion-reduce:animate-none',
      'composer-recording': 'animate-pulse text-err-ink disabled:text-muted motion-reduce:animate-none',
      'composer-send': 'text-accent-ink enabled:hover:text-white disabled:text-muted',
      // No entry animation: Safari replays @starting-style on hover, so the row flickered.
      'composer-stop': 'text-err-ink',
      // Keep other card actions beside the surface action.
      surface: 'absolute inset-0 focus-visible:outline-(length:--focus-width) focus-visible:-outline-offset-(--focus-width) focus-visible:outline-accent-edge',
      band: bandBox,
      'band-primary': bandBox,
      'external-link': [iconControlClass, iconBox, colorTransition, 'bg-transparent text-white hover:text-accent-ink'],
      // The execution action opens a screen. The content stays in place.
      execution: [
        'relative flex min-h-(--layout-action-row) w-full min-w-0 items-center gap-(--layout-compact) text-left face-app type-ui text-code-result enabled:hover:text-accent-ink after:absolute after:inset-x-0 after:-inset-y-1 after:-z-10 after:content-[""] mouse:min-h-(--layout-action-row) mouse:after:inset-y-0',
        colorTransition,
        focusRing,
      ],
      close: [iconControlClass, colorTransition, 'grid shrink-0 items-center bg-transparent text-current enabled:hover:text-accent-ink disabled:opacity-(--disabled-muted-opacity)'],
      sidebar: BAND_EDGE_CLASS,
      'load-more': 'text-dialog-hint',
      'load-more-error': 'text-err-ink',
      // The diff stylesheet sets the size and ink of toolbar and search actions.
      'diff-action': 'app-focus-ring',
      // Keep the mark quiet so the status reads first.
      'team-timeline': 'pointer-events-auto relative -my-(--layout-hairline) inline-flex min-h-(--layout-small-action) min-w-(--layout-small-action) shrink-0 items-center justify-end text-dialog-hint hover:text-white aria-pressed:text-white after:absolute after:-inset-2 after:content-[""] focus-visible:outline-none focus-visible:ring-(length:--focus-width) focus-visible:ring-accent-edge mouse:after:content-none',
      // The fold target sits below the timeline control.
      'team-fold': ['absolute inset-0', teamFocus],
      // A compact agent row uses the same focus ring as a wide row.
      'agent-row': ['group py-(--layout-xs) text-left', teamFocus],
      // A 24px by 32px pager cell has a 36px by 44px target.
      'pdf-pager': 'relative grid h-8 place-items-center bg-transparent emphasis-strong text-current transition-colors after:absolute after:-inset-1.5 after:content-[""] enabled:hover:text-accent-ink focus-visible:outline focus-visible:outline-(length:--focus-width) focus-visible:-outline-offset-(--focus-width) focus-visible:outline-accent-edge disabled:opacity-(--disabled-pager-opacity) motion-reduce:transition-none',
      // Month navigation keeps the same box for the arrows and Today.
      'calendar-nav': 'grid h-(--layout-menu-action) min-w-(--layout-menu-action) shrink-0 place-items-center text-dialog-hint outline-none transition-colors hover:text-accent-ink focus-visible:ring-(length:--focus-thin-width) focus-visible:ring-inset focus-visible:ring-accent-edge motion-reduce:transition-none',
    },
    size: {
      default: '',
      sm: '',
      panel: '',
      inline: '',
      icon: '',
      'icon-roomy': '',
      'icon-band': '',
      caption: '',
      band: '',
      'band-leading': '',
      passive: '',
    },
    align: { center: '', trailing: '' },
    // An anchor or a segmented control must keep its measured box during a press.
  },
  compoundVariants: [
    { variant: [...textFaces], size: [...textSizes], class: textControlWidth },
    { variant: [...textFaces], size: 'default', class: [textBox, textReach, 'min-h-(--layout-control-height) px-(--layout-button-inset) type-ui sm:px-(--layout-button-wide-inset) mouse:min-h-(--layout-control-height)'] },
    { variant: [...textFaces], size: 'sm', class: [textBox, textReach, 'h-(--height-sm) min-h-(--height-sm) px-(--layout-button-inset) self-center type-compact-control sm:px-(--layout-button-wide-inset)'] },
    { variant: [...textFaces], size: 'panel', class: [textBox, textReach, 'min-h-(--layout-control-height) px-(--layout-button-wide-inset) face-app type-ui mouse:min-h-(--layout-control-height)'] },
    {
      variant: [...textFaces], size: 'inline',
      class: [textBox, 'relative inline-flex h-(--layout-inline-height) min-h-(--layout-inline-height) self-center items-center justify-center px-(--layout-inline-inset) type-control-caption after:absolute after:inset-x-0 after:-top-(--layout-inline-reach) after:-bottom-(--layout-inline-reach) after:content-[""] mouse:h-(--layout-inline-height) mouse:min-h-(--layout-inline-height) mouse:after:content-none'],
    },
    { variant: [...textFaces, 'chip'], size: [...textSizes], class: 'enabled:active:opacity-(--hover-opacity)' },
    { variant: 'chip', size: 'default', class: [inlineChip(), textReach, textControlWidth, 'min-h-(--height-sm) justify-center'] },
    // The composer wraps the inline action and its remove button in one chip.
    { variant: 'chip', size: 'inline', class: 'h-4 pl-(--layout-compact) pr-(--layout-sm)' },
    // Keep the rest ink when a pointer stops on a button after a click. Ghost
    // brightens, and remove turns red. Destructive keeps a wash behind the ink.
    { variant: 'default', size: [...textSizes], class: ['border-accent bg-accent text-accent-foreground', dimmed] },
    { variant: 'cancel', size: [...textSizes], class: ['border-cancel/50 bg-cancel/10 text-cancel enabled:hover:bg-cancel/20', dimmed] },
    { variant: 'outline', size: [...textSizes], class: ['border-field-edge bg-transparent text-white enabled:hover:bg-white/5', dimmed] },
    {
      variant: 'ghost', size: [...textSizes],
      class: 'border-transparent bg-transparent text-dialog-hint enabled:hover:text-white disabled:border-transparent disabled:bg-transparent disabled:text-muted',
    },
    { variant: 'destructive', size: [...textSizes], class: ['border-err/40 bg-err/10 text-err enabled:hover:text-err-ink', dimmed] },
    // A remove action shares the close action's ink. Keep it legible at rest.
    {
      variant: 'remove', size: [...textSizes],
      class: 'border-transparent bg-transparent text-white enabled:hover:text-err-ink disabled:border-transparent disabled:bg-transparent disabled:text-muted',
    },
    // An overlay carries its own fill and ink so the content under it cannot hide it.
    {
      variant: 'overlay', size: [...textSizes],
      class: 'border-transparent bg-dialog-title text-dialog-title-foreground disabled:border-transparent disabled:bg-panel-2 disabled:text-muted',
    },
    {
      variant: [...textFaces], size: [...iconSizes],
      class: [iconControlClass, iconBox, colorTransition, 'items-center type-ui emphasis-strong disabled:text-muted'],
    },
    // Align a header glyph with row chevrons. Keep its extra reach inside the edge.
    {
      variant: [...textFaces], size: [...iconSizes], align: 'trailing',
      class: 'translate-x-2.5 mouse:translate-x-2 after:-left-3 after:-right-0.5',
    },
    { variant: [...textFaces], size: ['icon', 'icon-band'], class: 'type-icon-button' },
    { variant: 'default', size: [...iconSizes], class: 'bg-transparent text-accent-ink enabled:hover:text-white' },
    { variant: 'cancel', size: [...iconSizes], class: 'bg-transparent text-cancel enabled:hover:text-white' },
    { variant: 'outline', size: [...iconSizes], class: 'bg-transparent text-white enabled:hover:text-accent-ink' },
    { variant: 'ghost', size: [...iconSizes], class: 'bg-transparent text-dialog-hint enabled:hover:text-white' },
    { variant: 'destructive', size: [...iconSizes], class: 'bg-transparent text-err-ink' },
    { variant: 'remove', size: [...iconSizes], class: 'bg-transparent text-white enabled:hover:text-err-ink' },
    { variant: 'overlay', size: [...iconSizes], class: 'text-white enabled:hover:text-accent-ink' },
    { variant: ['meta', 'meta-picker'], class: [metaBox, colorTransition] },
    { variant: ['meta', 'meta-picker'], size: 'default', class: 'px-(--layout-xs) spacing-action-key' },
    { variant: ['meta', 'meta-picker'], size: 'sm', class: 'px-(--layout-xs) spacing-action-small [&>svg]:size-(--icon-mark)' },
    // The inline action sits next to the preceding words.
    { variant: ['meta', 'meta-picker'], size: 'inline', class: 'pr-(--layout-xs) pl-0 spacing-action-key' },
    { variant: ['link', 'link-token', 'link-band', 'link-tally'], class: [linkBox, colorTransition] },
    { variant: ['link', 'link-token', 'link-band'], size: 'default', class: 'type-ui' },
    { variant: ['link', 'link-token'], size: 'caption', class: 'type-caption-link' },
    {
      variant: [...composerVariants],
      // A 44px-tall target fits the strip. Its width reaches halfway into each gap.
      class: [
        iconControlClass,
        'grid size-(--icon-action) shrink-0 place-items-center rounded-none bg-transparent p-0 [&>svg]:size-(--icon-action) transition-colors motion-reduce:transition-none after:absolute after:left-1/2 after:top-1/2 after:size-(--layout-touch-target) after:-translate-x-1/2 after:-translate-y-1/2 after:content-[""]',
      ],
    },
    { variant: 'band', size: 'icon', class: [iconControlClass, 'group w-12 bg-transparent px-0 text-current enabled:hover:text-accent-ink mouse:w-9'] },
    { variant: ['band', 'band-primary'], size: 'default', class: [colorTransition, 'px-(--layout-gutter) text-current'] },
    { variant: 'band', size: 'default', class: 'focus-visible:bg-current/10' },
    { variant: 'band-primary', size: 'default', class: 'bg-accent bg-clip-padding focus-visible:bg-accent-2' },
    {
      variant: 'close', size: ['icon', 'sm'],
      class: 'size-auto justify-items-center self-center p-0 after:absolute after:left-1/2 after:top-1/2 after:size-(--layout-touch-target) after:-translate-x-1/2 after:-translate-y-1/2 after:content-[""]',
    },
    // Keep the close mark on the same rail as the section and row chevrons.
    { variant: 'close', size: 'band', class: 'w-12 justify-items-end self-stretch [&>svg]:mr-(--layout-gutter) mouse:w-9' },
    { variant: 'close', size: 'band-leading', class: 'justify-items-start self-stretch [&>svg]:ml-(--layout-gutter)' },
    { variant: ['load-more', 'load-more-error'], class: 'mt-(--layout-compact) flex w-full min-w-0 items-center gap-(--layout-gap) face-app type-control-caption' },
    {
      variant: ['load-more', 'load-more-error'], size: 'default',
      class: [colorTransition, focusRing, 'min-h-(--layout-choice-height) enabled:hover:text-white mouse:min-h-(--layout-choice-height)'],
    },
    { variant: ['load-more', 'load-more-error'], size: 'passive', class: 'min-h-(--layout-small-action)' },
    { variant: 'agent-row', size: 'default', class: 'enabled:hover:bg-white/5' },
    { variant: 'pdf-pager', size: 'default', class: 'w-6' },
    // The zoom label needs room for a percentage.
    { variant: 'pdf-pager', size: 'inline', class: 'box-content min-w-[4ch] px-(--layout-xs)' },
  ],
  defaultVariants: {
    variant: 'default',
    size: 'default',
    align: 'center',
  },
});

type ButtonStyle = VariantProps<typeof buttonVariants>;

export function getButtonBehavior(variant: ButtonStyle['variant'], size: ButtonStyle['size']) {
  if (textFaces.some((face) => face === variant)) {
    // The text face inherits the native submit default. Icon actions use type=button.
    return iconSizes.some((iconSize) => iconSize === size) ? 'tap' : 'form';
  }
  if (variant === 'plain' || variant === 'chip') return 'tap';
  if (variant === 'meta' || variant === 'meta-picker') return 'tap';
  if (composerVariants.some((face) => face === variant)) return 'composer';
  return 'native';
}
