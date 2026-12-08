import { cva, type VariantProps } from 'class-variance-authority';

import { BAND_EDGE_CLASS, iconControlClass } from './classes';

const textFaces = ['default', 'outline', 'ghost', 'destructive', 'remove', 'overlay'] as const;
const textSizes = ['default', 'sm', 'panel', 'inline'] as const;
const iconSizes = ['icon', 'icon-roomy', 'icon-band'] as const;
const composerVariants = ['composer', 'composer-recording', 'composer-send', 'composer-stop'] as const;

const dimmed = 'disabled:border-edge disabled:bg-panel-2 disabled:text-muted';
// Extend the box inside the 1px border to a 44px touch target.
const textReach =
  'relative after:absolute after:inset-x-0 after:-top-[7px] after:-bottom-[7px] after:content-[""] mouse:after:content-none';
const textBox =
  'rounded-none border py-0.5 font-bold transition-[background-color,border-color,color,opacity,transform,translate,scale,rotate] duration-150 focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60 disabled:cursor-not-allowed disabled:opacity-100 motion-reduce:transition-none';
const colorTransition = 'transition-colors duration-150 motion-reduce:transition-none';
const focusRing = 'focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60';
const iconBox =
  'grid size-8 shrink-0 place-items-center self-center after:absolute after:-inset-1.5 after:content-[""] mouse:after:content-none';
const metaBox =
  'relative inline-flex min-h-8 min-w-11 items-center gap-1 py-1 text-left font-mono text-meta font-semibold uppercase tracking-normal after:absolute after:inset-x-0 after:-top-1.5 after:-bottom-1.5 after:content-[""] enabled:hover:text-accent-ink focus-visible:text-accent-ink focus-visible:outline-none mouse:min-h-7 mouse:min-w-7 mouse:after:content-none';
const linkBox = 'min-w-0 text-left font-mono focus-visible:outline-none disabled:cursor-not-allowed';
const proseLink = 'px-1 text-dialog-foreground enabled:hover:text-accent-ink focus-visible:bg-hover';
const inlineLink =
  'relative select-none whitespace-nowrap after:absolute after:inset-x-0 after:-inset-y-3.5 after:content-[""] enabled:hover:underline focus-visible:underline mouse:after:content-none';
const bandBox =
  'grid shrink-0 place-items-center self-stretch whitespace-nowrap font-mono text-meta font-bold focus-visible:outline-none disabled:cursor-not-allowed disabled:opacity-60 sm:text-ui mouse:text-meta';
const teamFocus = 'rounded-none focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-inset focus-visible:ring-accent';
// Keep the comment mark above the item as it grows against the camera.
const canvasComment =
  'absolute -right-2.5 bottom-[calc(100%+2px)] z-10 flex cursor-pointer items-center border border-field-edge bg-ink text-[color:var(--cv-ink)] hover:border-accent aria-expanded:border-accent aria-expanded:bg-accent aria-expanded:text-accent-foreground focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-accent motion-reduce:transition-none origin-[calc(100%-0.625rem)_100%] scale-[var(--cv-mark,1)] after:absolute after:left-1/2 after:top-1/2 after:min-h-full after:min-w-full after:w-[calc(44px*var(--cv-hit,1))] after:h-[calc(44px*var(--cv-hit,1))] after:-translate-x-1/2 after:-translate-y-1/2 mouse:after:w-[calc(24px*var(--cv-hit,1))] mouse:after:h-[calc(24px*var(--cv-hit,1))]';
const disclosureFocus = 'focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-inset focus-visible:ring-white';
const machineTab =
  "relative inline-flex h-8 shrink-0 items-center gap-1.5 rounded-none border border-field-edge px-2.5 font-mono text-meta transition-colors duration-150 after:absolute after:inset-x-0 after:-inset-y-1.5 after:content-[''] focus-visible:outline-2 focus-visible:-outline-offset-1 motion-reduce:transition-none mouse:h-7 mouse:after:content-none";
const swipeAction =
  'flex min-w-0 flex-1 flex-col items-center justify-center gap-1 border-l border-edge-strong font-mono text-chip font-bold uppercase tracking-[0.08em] transition-colors duration-150 focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-inset focus-visible:ring-accent/60 motion-reduce:transition-none';
const folderCrumb =
  'relative max-w-40 shrink-0 truncate px-0.5 transition-colors duration-150 after:absolute after:inset-x-0 after:-top-1.5 after:-bottom-1.5 after:content-[""] focus-visible:bg-hover focus-visible:outline-none motion-reduce:transition-none mouse:after:content-none';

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
      default: '',
      outline: '',
      ghost: '',
      destructive: '',
      remove: '',
      overlay: '',
      meta: 'text-dialog-hint',
      'meta-picker':
        'text-dialog-hint-key underline decoration-dialog-edge decoration-1 underline-offset-4 enabled:hover:decoration-accent',
      link: proseLink,
      'link-token': [proseLink, 'truncate underline decoration-dotted underline-offset-2'],
      // Band and tally links take the ink of their row. Reach keeps the row at its own height.
      'link-band': [inlineLink, 'font-bold uppercase tracking-[0.06em] text-current disabled:opacity-60'],
      'link-tally': inlineLink,
      composer: 'text-dialog-hint enabled:hover:text-dialog-hint-key disabled:text-muted',
      'composer-recording': 'animate-pulse text-err-ink disabled:text-muted motion-reduce:animate-none',
      'composer-send': 'text-accent-ink enabled:hover:text-white disabled:scale-100 disabled:text-muted',
      'composer-stop': 'text-err-ink starting:scale-90 starting:opacity-0',
      // Keep other card actions beside the surface action.
      surface: 'absolute inset-0 focus-visible:outline-2 focus-visible:-outline-offset-2 focus-visible:outline-accent',
      band: bandBox,
      'band-primary': bandBox,
      'external-link': [iconControlClass, iconBox, colorTransition, 'bg-transparent text-white hover:bg-white/5 mouse:size-7'],
      // The execution action opens a screen. The content stays in place.
      execution: [
        'relative flex min-h-9 w-full min-w-0 items-center gap-1.5 text-left font-mono text-ui text-code-result enabled:hover:text-accent-ink after:absolute after:inset-x-0 after:-inset-y-1 after:-z-10 after:content-[""] mouse:min-h-7 mouse:after:inset-y-0',
        colorTransition,
        focusRing,
      ],
      close: [iconControlClass, colorTransition, 'grid shrink-0 items-center bg-transparent text-current disabled:cursor-not-allowed disabled:opacity-40'],
      sidebar: BAND_EDGE_CLASS,
      'load-more': 'text-dialog-hint',
      'load-more-error': 'text-err-ink',
      // The diff stylesheet sets the size and fill of toolbar and search actions.
      'diff-action': 'app-focus-ring',
      // A command with a label can shrink and truncate in the diff toolbar.
      'diff-command': 'diff-command app-focus-ring',
      // The line number is also the selection target in the gutter.
      'diff-line': 'diff-line-button app-focus-ring',
      // The gutter sets when this comment action is visible.
      'diff-comment': 'diff-add-comment app-focus-ring',
      // The file header sets the fold target.
      'diff-fold': 'diff-fold app-focus-ring',
      // The tree stylesheet gives folder rows their mark.
      'diff-tree-folder': 'diff-tree-folder app-focus-ring',
      // The tree stylesheet marks the current file.
      'diff-tree-file': 'diff-tree-file app-focus-ring',
      // Keep the mark quiet so the status reads first.
      'team-timeline': 'pointer-events-auto relative -my-0.5 inline-flex min-h-6 min-w-6 shrink-0 items-center justify-end pr-0.5 text-dialog-hint hover:text-white aria-pressed:text-white after:absolute after:-inset-2 after:content-[""] focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60 mouse:after:content-none',
      // The fold target sits below the timeline control.
      'team-fold': ['absolute inset-0', teamFocus],
      // A compact agent row uses the same focus ring as a wide row.
      'agent-row': ['group py-1 text-left', teamFocus],
      // The play action fills the media frame before playback starts.
      'canvas-media': 'group/media relative flex cursor-pointer items-center text-left',
      // Show the add mark on focus, hover, or while the person adds comments.
      'canvas-add-comment': [canvasComment, 'pointer-events-none size-5 justify-center opacity-0 transition-opacity duration-150 aria-expanded:pointer-events-auto aria-expanded:opacity-100 focus-visible:pointer-events-auto focus-visible:opacity-100 [[data-canvas][data-commenting=true]_&]:pointer-events-auto [[data-canvas][data-commenting=true]_&]:opacity-100 mouse:group-hover/item:pointer-events-auto mouse:group-hover/item:opacity-100'],
      // Keep the comment count visible.
      'canvas-comments': [canvasComment, 'h-5 min-w-5 gap-1 px-1 font-mono text-meta font-bold tabular-nums transition-colors duration-150 data-[canvas-talk=resolved]:aria-[expanded=false]:border-dashed'],
      // The selection surface follows the shape of the item.
      'canvas-select': ['absolute inset-0 cursor-pointer hover:bg-white/5 focus-visible:outline-2 focus-visible:outline-offset-2 focus-visible:outline-accent/60', colorTransition],
      // The image fills the control that opens it.
      'image-zoom': 'max-w-full cursor-zoom-in appearance-none border-0 bg-transparent p-0 text-left',
      // The pen swatch keeps its size inside the touch target.
      'pen-color': 'flex min-h-11 min-w-11 shrink-0 items-center justify-center mouse:min-h-7 mouse:min-w-7',
      // The current transcript line uses the accent fill.
      'transcript-line': 'block w-full min-w-0 cursor-pointer whitespace-pre-wrap break-words border-0 bg-transparent py-0.5 text-left text-meta italic text-dialog-hint mouse:hover:text-accent aria-[current=true]:bg-accent aria-[current=true]:text-accent-foreground mouse:aria-[current=true]:hover:text-accent-foreground',
      // A 24px by 32px pager cell has a 36px by 44px target.
      'pdf-pager': 'relative grid h-8 place-items-center bg-transparent font-bold text-current transition-colors duration-150 after:absolute after:-inset-1.5 after:content-[""] enabled:hover:bg-current/10 focus-visible:outline focus-visible:outline-2 focus-visible:-outline-offset-2 focus-visible:outline-accent disabled:cursor-not-allowed disabled:opacity-55 motion-reduce:transition-none',
      // The detail action uses the same columns as a passive log row.
      'log-detail': 'cursor-pointer select-none app-focus-ring',
      // A shortcut has a 44px touch target and a 20px pointer face.
      shortcut: 'inline-flex h-11 min-h-11 min-w-11 shrink-0 items-center justify-center gap-1.5 whitespace-nowrap px-1.5 font-mono text-meta font-bold normal-case tracking-normal text-dialog-hint hover:text-white data-[lit]:text-accent-ink data-[lit]:hover:text-accent-ink transition-colors duration-150 focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60 motion-reduce:transition-none mouse:-mx-1 mouse:h-5 mouse:min-h-5 mouse:min-w-0 mouse:px-1',
      // Month navigation keeps the same box for the arrows and Today.
      'calendar-nav': 'grid h-9 min-w-9 shrink-0 place-items-center px-1.5 text-dialog-hint outline-none transition-colors duration-150 hover:text-accent-ink focus-visible:ring-1 focus-visible:ring-inset focus-visible:ring-accent motion-reduce:transition-none mouse:h-7 mouse:min-w-7',
      // Each day fills its cell and keeps the focus ring inside it.
      'calendar-day': 'relative grid h-10 place-items-center text-body tabular-nums outline-none transition-colors duration-150 focus-visible:ring-1 focus-visible:ring-inset motion-reduce:transition-none mouse:h-8 mouse:text-ui',
      // The date and time field keeps its frame marked while the panel is open.
      'date-time-trigger': "relative flex h-8 w-full min-w-0 items-center gap-2 rounded-none border border-field-edge bg-input px-2.5 text-left font-mono text-ui text-white after:absolute after:inset-x-0 after:-inset-y-1.5 after:content-[''] enabled:hover:text-accent-ink focus-visible:border-accent focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-accent/30 disabled:cursor-not-allowed disabled:text-muted data-[state=open]:border-accent sm:px-3 mouse:h-7 mouse:after:content-none",
      // The select-all mark aligns with the row numbers.
      'table-select-all': 'h-full w-full px-2 text-right text-chip font-bold text-code-foreground',
      // A sort control keeps its glyph next to the column label.
      'table-sort': 'flex h-full w-full max-w-[34ch] items-center gap-1 px-2 text-meta font-semibold text-code-foreground',
      // A row number and its selection mark share the same cell.
      'table-select-row': 'flex h-full w-full items-center justify-end px-2 text-chip tabular-nums text-dialog-hint',
      // The settings chevron shares the selected fill of the adjacent engine cell.
      'settings-choice-disclosure': [iconControlClass, 'grid min-h-11 w-11 place-items-center transition-[background-color,color] duration-150 active:bg-accent-2 motion-reduce:transition-none mouse:min-h-8 mouse:w-10'],
      // The fold target sits below the separate action in a settings header.
      'settings-header-overlay': 'peer absolute inset-0 focus-visible:bg-hover focus-visible:outline-none',
      // With no separate action, the full settings header is the fold target.
      'settings-header': 'w-full text-left transition-colors duration-150 enabled:hover:text-accent-ink focus-visible:bg-hover focus-visible:outline-none motion-reduce:transition-none',
      // The settings choice list opens from the row that shows the current value.
      'settings-disclosure': 'flex min-h-12 w-full min-w-0 items-center gap-3 px-3 py-2 text-left sm:px-4 transition-colors duration-150 enabled:hover:text-accent-ink focus-visible:bg-hover focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-inset focus-visible:ring-accent motion-reduce:transition-none mouse:min-h-10',
      // The access legend spans the editor and aligns with its add controls.
      'access-disclosure': 'flex w-full min-w-0 items-center gap-2 text-left transition-colors duration-150 enabled:hover:text-accent-ink focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent motion-reduce:transition-none',
      // Trigger kinds share the space in the automation header.
      'automation-trigger-kind': 'min-h-8 min-w-0 flex-1 truncate px-1 transition-colors duration-150 focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-inset focus-visible:ring-accent/60 disabled:opacity-45 motion-reduce:transition-none mouse:min-h-7',
      // A wizard step keeps its box when it is unavailable.
      'automation-step': 'min-h-7 transition-colors duration-150 disabled:opacity-45 motion-reduce:transition-none mouse:min-h-6',
      // A parent session name fits in the export path.
      'subagent-path': 'min-w-0 truncate rounded-none text-left hover:underline focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-accent',
      // A failed tool row jumps to its turn and keeps the scope next to the message.
      'tool-failure': 'flex min-h-8 w-full min-w-0 items-baseline gap-2 text-left mouse:min-h-6 mouse:hover:text-accent-ink',
      // The outline rail keeps its pointer events for scrubbing.
      'transcript-outline-rail': 'flex w-8 touch-none select-none flex-col items-center gap-0.75 py-3 transition-opacity duration-200 [-webkit-touch-callout:none] focus-visible:bg-hover focus-visible:opacity-100 focus-visible:outline-none motion-reduce:transition-none',
      // Each outline row opens a turn and leaves room for its metadata.
      'transcript-outline-row': 'flex w-full items-baseline gap-2 px-3 py-2.5 text-left text-ui transition-colors duration-150 focus-visible:bg-hover focus-visible:text-dialog-foreground focus-visible:outline-none motion-reduce:transition-none mouse:py-1.5',
      // Use the full cell width so long artifact names truncate inside it.
      'artifact-tile': 'flex min-h-11 w-full min-w-0 flex-col border border-field-edge bg-panel text-left group/artifact transition-colors focus-visible:outline-2 focus-visible:outline-accent',
      // The task name opens output and truncates inside its column.
      'background-task-name': 'block w-full truncate text-left font-bold focus-visible:outline-none',
      // The title keeps its text style when it becomes an input.
      'editable-name': 'text-left mouse:hover:text-accent-ink focus-visible:outline-none focus-visible:underline',
      // Put the focus ring around the full project title cell.
      'project-disclosure': ['absolute inset-0', disclosureFocus],
      // Put the focus ring inside the group band.
      'group-disclosure': ['flex min-w-0 items-center gap-0 py-1.5 pl-3 text-left', disclosureFocus],
      // The palette tile gives the swatch room for a touch target.
      'group-colour': 'flex min-h-11 min-w-11 shrink-0 items-center justify-center mouse:min-h-9 mouse:min-w-9',
      // The strip clips the tab, so put the focus outline inside its frame.
      'machine-tab': [machineTab, 'text-dialog-hint hover:border-accent hover:text-white focus-visible:outline-white'],
      // Keep the frame width when the selected tab gains a fill.
      'machine-tab-selected': [machineTab, 'bg-accent/15 font-bold text-white focus-visible:outline-white'],
      // Use the error ink for the reconnect action and its outline.
      'machine-tab-offline': [machineTab, 'text-err-ink focus-visible:outline-err-ink'],
      // The back action shares the sidebar toggle's edge box.
      'band-back': BAND_EDGE_CLASS,
      // The parent chevron includes the gap beside the title in its hit area.
      'parent-mark': 'flex shrink-0 items-center self-stretch pl-[calc(0.75rem+env(safe-area-inset-left))] pr-2 text-white',
      // Hover on the chevron or path underlines the parent path.
      'parent-path': 'block max-w-full truncate rounded-none text-left group-has-[[data-parent-link]:hover]/parent:underline focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-accent',
      // Neutral actions use the row's hover fill and normal ink.
      'swipe-action': [swipeAction, 'bg-hover text-white'],
      // Pair the amber fill with its legible accent ink.
      'swipe-action-accent': [swipeAction, 'bg-accent/15 text-accent-ink'],
      // Pair the error fill with its legible error ink.
      'swipe-action-destructive': [swipeAction, 'bg-err-surface text-err-ink'],
      // Keep the press fill during a drag until the pointer releases.
      'session-row': 'data-pressed:bg-hover active:bg-hover focus-visible:bg-hover focus-visible:outline-none',
      // The result fills the row so it opens from any part of the snippet.
      'message-result': 'block w-full py-2 pl-4 pr-3 text-left active:bg-hover focus-visible:bg-hover focus-visible:outline-none',
      // The crumb has extra touch reach inside the path field.
      'folder-crumb': [folderCrumb, 'text-accent-ink mouse:hover:text-white'],
      // The current location stays in the path with stronger ink.
      'folder-crumb-current': [folderCrumb, 'font-bold text-white'],
      // An artifact link opens from its place in the prose.
      'artifact-link': 'inline text-left',
      // The floating transcript action returns to the newest messages.
      'jump-to-latest': 'inline-flex min-h-8 items-center gap-1.5 rounded-none border border-dialog-edge bg-button px-3 font-mono text-ui font-bold text-button-foreground shadow-float transition-[opacity,transform,translate,scale,rotate,background-color] duration-150 after:absolute after:inset-x-0 after:-top-1.5 after:-bottom-1.5 after:content-[""] focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60 active:scale-[0.97] starting:translate-y-2 starting:opacity-0 motion-reduce:transition-none mouse:min-h-7 mouse:px-2.5 mouse:text-meta mouse:after:content-none',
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
    pressEffect: { scale: '', none: '' },
  },
  compoundVariants: [
    { variant: [...textFaces], size: 'default', class: [textBox, textReach, 'min-h-8 px-2.5 text-ui sm:px-3 mouse:min-h-7'] },
    { variant: [...textFaces], size: 'sm', class: [textBox, textReach, 'h-8 min-h-8 px-2.5 self-center text-ui sm:px-3 mouse:h-7 mouse:min-h-7 mouse:text-meta'] },
    { variant: [...textFaces], size: 'panel', class: [textBox, textReach, 'min-h-8 px-3 font-mono text-ui mouse:min-h-7'] },
    {
      variant: [...textFaces], size: 'inline',
      class: [textBox, 'relative inline-flex h-6 min-h-6 self-center items-center justify-center px-2 text-meta after:absolute after:inset-x-0 after:-top-2.5 after:-bottom-2.5 after:content-[""] mouse:h-5 mouse:min-h-5 mouse:after:content-none'],
    },
    {
      variant: [...textFaces], size: [...textSizes], pressEffect: 'scale',
      class: 'active:scale-[0.98] disabled:active:scale-100',
    },
    // Keep the rest ink when a pointer stops on a button after a click. Ghost
    // brightens, and remove turns red. Destructive keeps a wash behind the ink.
    { variant: 'default', size: [...textSizes], class: ['border-accent bg-accent text-accent-foreground', dimmed] },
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
      class: [iconControlClass, iconBox, colorTransition, 'items-center text-ui font-bold disabled:cursor-not-allowed disabled:text-muted'],
    },
    // Align a header glyph with row chevrons. Keep its extra reach inside the edge.
    {
      variant: [...textFaces], size: [...iconSizes], align: 'trailing',
      class: 'translate-x-2.5 mouse:translate-x-2 after:-left-3 after:-right-0.5',
    },
    { variant: [...textFaces], size: ['icon', 'icon-roomy'], class: 'mouse:size-7' },
    { variant: [...textFaces], size: 'icon-band', class: 'mouse:size-6' },
    { variant: [...textFaces], size: ['icon', 'icon-band'], class: 'mouse:text-meta' },
    { variant: 'default', size: [...iconSizes], class: 'bg-transparent text-accent-ink enabled:hover:bg-white/5' },
    { variant: 'outline', size: [...iconSizes], class: 'bg-transparent text-white enabled:hover:bg-white/5' },
    { variant: 'ghost', size: [...iconSizes], class: 'bg-transparent text-dialog-hint enabled:hover:text-white' },
    { variant: 'destructive', size: [...iconSizes], class: 'bg-transparent text-err-ink' },
    { variant: 'remove', size: [...iconSizes], class: 'bg-transparent text-white enabled:hover:text-err-ink' },
    { variant: 'overlay', size: [...iconSizes], class: 'bg-dialog-title text-dialog-title-foreground' },
    { variant: ['meta', 'meta-picker'], class: [metaBox, colorTransition] },
    { variant: ['meta', 'meta-picker'], size: 'default', class: 'px-1 mouse:tracking-[0.08em]' },
    { variant: ['meta', 'meta-picker'], size: 'sm', class: 'px-1 mouse:tracking-normal mouse:[&>svg]:size-2.5' },
    // The inline action sits next to the preceding words.
    { variant: ['meta', 'meta-picker'], size: 'inline', class: 'pr-1 pl-0 mouse:tracking-[0.08em]' },
    { variant: ['link', 'link-token', 'link-band', 'link-tally'], class: [linkBox, colorTransition] },
    { variant: ['link', 'link-token', 'link-band'], size: 'default', class: 'text-ui' },
    { variant: ['link', 'link-token'], size: 'caption', class: 'text-ui mouse:text-chip' },
    {
      variant: [...composerVariants],
      // A 44px-tall target fits the strip. Its width reaches halfway into each gap.
      class: [
        iconControlClass,
        'grid size-8 shrink-0 place-items-center bg-transparent transition-[background-color,color,opacity,transform,translate,scale,rotate] duration-150 active:scale-[0.94] motion-reduce:transition-none after:absolute after:left-1/2 after:top-1/2 after:h-11 after:w-9 after:-translate-x-1/2 after:-translate-y-1/2 after:content-[""] mouse:size-7 mouse:after:content-none',
      ],
    },
    { variant: 'band', size: 'icon', class: [iconControlClass, 'group w-12 bg-transparent px-0 text-current mouse:w-9'] },
    { variant: ['band', 'band-primary'], size: 'default', class: [colorTransition, 'px-3 text-current sm:px-4 mouse:px-3'] },
    { variant: 'band', size: 'default', class: 'focus-visible:bg-current/10' },
    { variant: 'band-primary', size: 'default', class: 'bg-accent bg-clip-padding focus-visible:bg-accent-2' },
    {
      variant: 'close', size: ['icon', 'sm'],
      class: 'size-8 justify-items-center self-center after:absolute after:left-1/2 after:top-1/2 after:size-11 after:-translate-x-1/2 after:-translate-y-1/2 after:content-[""] mouse:size-7 mouse:after:content-none',
    },
    // Keep the close mark on the same rail as the section and row chevrons.
    { variant: 'close', size: 'band', class: 'w-12 justify-items-end self-stretch pr-3 sm:pr-4 mouse:w-9' },
    { variant: 'close', size: 'band-leading', class: 'w-12 justify-items-start self-stretch pl-3 mouse:w-9' },
    { variant: ['load-more', 'load-more-error'], class: 'mt-1.5 flex w-full min-w-0 items-center gap-2 font-mono text-meta' },
    {
      variant: ['load-more', 'load-more-error'], size: 'default',
      class: [colorTransition, focusRing, 'min-h-11 enabled:hover:text-white mouse:min-h-7'],
    },
    { variant: ['load-more', 'load-more-error'], size: 'passive', class: 'min-h-6' },
    { variant: 'agent-row', size: 'default', class: 'enabled:hover:bg-white/5' },
    { variant: 'pdf-pager', size: 'default', class: 'w-6' },
    // The zoom label needs room for a percentage.
    { variant: 'pdf-pager', size: 'inline', class: 'box-content min-w-[4ch] px-1' },
  ],
  defaultVariants: {
    variant: 'default',
    size: 'default',
    align: 'center',
    pressEffect: 'scale',
  },
});

type ButtonStyle = VariantProps<typeof buttonVariants>;

export function getButtonBehavior(variant: ButtonStyle['variant'], size: ButtonStyle['size']) {
  if (textFaces.some((face) => face === variant)) {
    // The text face inherits the native submit default. Icon actions use type=button.
    return iconSizes.some((iconSize) => iconSize === size) ? 'tap' : 'form';
  }
  if (variant === 'meta' || variant === 'meta-picker') return 'tap';
  if (composerVariants.some((face) => face === variant)) return 'composer';
  return 'native';
}
