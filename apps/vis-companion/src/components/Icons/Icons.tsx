import { iconSize } from '@/lib/ui/classes';
/**
 * App icon vocabulary backed by Lucide. Screens import these semantic names,
 * never `lucide-react`, raw SVGs or font glyphs as controls. Lucide has no brand
 * marks, so `GitHubMark` is the one drawn here. Icon boxes scale with
 * adjacent type while Lucide stroke width stays unchanged; status columns use the
 * shared circular family. Terminal choice marks and the text spinner remain text.
 */
import {
  AudioLines,
  Phone,
  LetterA,
  PenTool,
  TextCursor,
  MousePointer2,
  PenLine,
  Pipette,
  Redo2,
  Type,
  Brain,
  Coffee,
  CircleHelp,
  Info,
  PlugZap,
  Unplug,
  FileDiff,
  CodeXml,
  SquareTerminal,
  Crosshair,
  ListTree,
  ScanSearch,
  ScanQrCode,
  MonitorSmartphone,
  Moon,
  Sun,
  Minimize2,
  Rows2,
  FolderOpen,
  GitPullRequest,
  Radio,
  GitCommitHorizontal,
  GitBranch,
  List,
  ListChecks,
  PanelsTopLeft,
  Activity,
  ChartGantt,
  Clock,
  Mail,
  User,
  Sparkle,
  Users,
  Database,
  Cloud,
  Server,
  Shield,
  LockKeyhole,
  KeyRound,
  Wrench,
  Rocket,
  Bot,
  Network,
  LogIn,
  FlaskConical,
  Music,
  BookOpen,
  SquareKanban,
  File,
  FileArchive,
  FileBraces,
  FileCode2,
  FileCog,
  FileDiff as FileDiffMark,
  FileKey,
  FileLock,
  FileSpreadsheet,
  FileTerminal,
  FileType,
  Container,
  MessageSquarePlus,
  FileText,
  FlaskConicalOff,
  FolderTree,
  Pilcrow,
  Rows3,
  SquareChevronRight,
  SquareDashedMousePointer,
  SquareDot,
  SquareMinus,
  SquarePlus,
  TextWrap,
  Archive,
  ArrowDown,
  ArrowLeft,
  ArrowRight,
  ArrowUp,
  ArrowUpRight,
  CalendarDays,
  Camera,
  Printer,
  ZoomIn,
  ChartNoAxesColumn,
  Check,
  ChevronDown,
  ChevronLeft,
  ChevronRight,
  ChevronUp,
  ChevronsDownUp,
  ChevronsLeftRight,
  ChevronsUpDown,
  Circle,
  CircleAlert,
  CircleCheck,
  CircleDashed,
  CircleDot,
  CircleSlash,
  CircleX,
  Columns2,
  Copy,
  Crop,
  Download,
  Upload,
  Volume2,
  VolumeX,
  Ellipsis,
  EllipsisVertical,
  GripVertical,
  Eraser,
  Folder,
  FolderPlus,
  LayoutList,
  GitFork,
  Globe,
  Image,
  LayoutGrid,
  LoaderCircle,
  Logs,
  type LucideIcon,
  MessageSquareMore,
  Maximize2,
  Box,
  Package,
  Workflow,
  Timer,
  MemoryStick,
  Mic,
  MicOff,
  MonitorDot,
  Video,
  Minus,
  PanelLeft,
  PanelRight,
  Paperclip,
  ClipboardPaste,
  Pause,
  Pencil,
  Save,
  Pin,
  Play,
  ListFilter,
  Plus,
  Eye,
  EyeOff,
  RefreshCw,
  Reply,
  Search,
  Settings,
  SlidersHorizontal,
  FlipHorizontal,
  FlipVertical,
  RotateCcw,
  Share2,
  Square,
  SquarePen,
  SquareSplitHorizontal,
  SwatchBook,
  Trash2,
  TriangleAlert,
  Undo2,
  X,
  Zap,
} from 'lucide-react';
import { appIconName } from '@/lib/view';
import type { ViewAppIcon } from '@/lib/wire.generated';

/** One class list from parts, so an absent one leaves no hole behind. */
const classes = (...parts: (string | false | undefined)[]) =>
  parts.filter(Boolean).join(' ').replace(/\s+/g, ' ').trim();

/** Does this class list already say how big the mark is? */
const slashIcons: Partial<Record<string, LucideIcon>> = {
  '/goal': Crosshair, '/plan': ListTree, '/review': ScanSearch, '/compact': Minimize2,
  '/clear': Eraser, '/reload': RefreshCw, '/rename': Pencil, '/cd': FolderOpen,
  '/new-session': MessageSquarePlus,
};

export function SlashIcon({ name, className }: { name: string; className: string }) {
  return <Mark icon={slashIcons[name] ?? SquareTerminal} className={className} />;
}

const NAMES_A_SIZE = /(?:^|\s)(?:size|[hw])-/;

/**
 * Every mark on the same terms: this app's size floor, and `aria-hidden`,
 * because an icon inside an already-labelled control is decoration. Everything
 * else — grid, stroke, caps, joins — is the library's, untouched.
 *
 * `fill` defaults to the library's own "none" HERE, never to `undefined`: Lucide
 * spreads the caller's props after its defaults, so an undefined fill erased the
 * attribute and every outline mark shipped as a filled silhouette (build 5395).
 */
function Mark({
  icon: Drawn,
  className,
  fill = 'none',
}: {
  icon: LucideIcon;
  className?: string;
  fill?: 'none' | 'currentColor';
}) {
  return (
    <Drawn
      className={classes('shrink-0', !NAMES_A_SIZE.test(className ?? '') && iconSize.row, className)}
      fill={fill ?? 'none'}
      aria-hidden="true"
    />
  );
}

/**
 * A MARK SITS ON THE BASELINE, and its box is taller than the cap beside it: a
 * 12px ring centres its ink 6px above the baseline, while 11px type centres its
 * caps 3.9px above it. Two pixels down is the difference — measured, and the same
 * two at every step this app sets a mark inside (`text-meta` 10, `text-ui` 11,
 * `text-body` 12); the reason a mark that is geometrically right still reads a
 * hair high until it is moved.
 *
 * Only a mark sharing a line WITH TYPE takes it. A mark that is a control's whole
 * face is centred by its own box and must never be nudged.
 */
export const MARK_NUDGE = 'translate-y-[2px]';

export function KeepAwakeIcon() {
  return <Mark icon={Coffee} className="size-(--icon-action)" />;
}

export function ScanPairingIcon({ className }: { className?: string }) {
  return <Mark icon={ScanQrCode} className={className} />;
}

export function SunIcon({ className }: { className?: string }) {
  return <Mark icon={Sun} className={className} />;
}

export function MoonIcon({ className }: { className?: string }) {
  return <Mark icon={Moon} className={className} />;
}

export function DeviceIcon({ className }: { className?: string }) {
  return <Mark icon={MonitorSmartphone} className={className} />;
}

export function InfoIcon({ className }: { className?: string }) {
  return <Mark icon={Info} className={className} />;
}

/** Opens an explanation. A ringed question mark, not a `?` set in the body font. */
export function HelpIcon({ className }: { className?: string }) {
  return <Mark icon={CircleHelp} className={className} />;
}

export function FolderIcon({ open, hasNews }: { open: boolean; hasNews?: boolean }) {
  return <Mark icon={open ? FolderOpen : Folder} className={hasNews ? 'size-(--icon-row) text-status-new' : 'size-(--icon-row) text-dialog-hint'} />;
}

const sidebarMarks = { files: FolderOpen, browser: Globe, review: GitPullRequest, processes: Activity, live: Radio };

export function SidebarTabIcon({ tab }: { tab: keyof typeof sidebarMarks }) {
  return <Mark icon={sidebarMarks[tab]} className="size-(--icon-row)" />;
}

/** The mark of an ATTACHMENT. */
export function ClipIcon({ className }: { className?: string }) {
  return <Mark icon={Paperclip} className={className} />;
}

/** A PASTE that the message holds folded: click it to read the pasted text. */
export function PasteIcon({ className }: { className?: string }) {
  return <Mark icon={ClipboardPaste} className={className} />;
}

/** The way out of a dialog. Two strokes, not a `✕` set in the body font. */
export function CloseIcon({ className }: { className?: string }) {
  return <Mark icon={X} className={className} />;
}

/** Remove every stroke from the current drawing. */
export function ClearIcon({ className }: { className?: string }) {
  return <Mark icon={Eraser} className={className} />;
}
/**
 * THE MARK OF SEARCH, and the one convention nobody gets to be creative about: a
 * schematic magnifying glass, INSIDE the open field and leading it. A bare framed box
 * on the bar reads as "some input"; the glass says what typing here does before a
 * placeholder is read. It is ink, not a control — the field's own label speaks it.
 */
export function SearchIcon({ className }: { className?: string }) {
  return <Mark icon={Search} className={className} />;
}

export function SearchResultIcon({ kind, className }: { kind: 'user' | 'vis'; className?: string }) {
  return <Mark icon={kind === 'user' ? User : Sparkle} className={className} />;
}

/** A field that opens a calendar to choose a day. */
export function CalendarIcon({ className }: { className?: string }) {
  return <Mark icon={CalendarDays} className={className} />;
}

/**
 * A disclosure: the same Lucide path points right when closed and down when open.
 * Rotate the path inside its fixed SVG viewport, not the viewport itself, so
 * the icon box stays the same size throughout the transition.
 *
 * `back` points left. It uses the same path as the other states.
 */
export function ChevronIcon({
  open = false,
  back = false,
  className,
}: {
  open?: boolean;
  /** Points the way OUT — a back button, a step retraced. Ignored while `open`. */
  back?: boolean;
  className?: string;
}) {
  return (
    <Mark
      icon={ChevronRight}
      className={classes(
        '[&>path]:origin-center [&>path]:transition-transform motion-reduce:[&>path]:transition-none',
        open ? '[&>path]:rotate-90' : back && '[&>path]:rotate-180',
        className,
      )}
    />
  );
}

/** The closed-list mark of a dropdown: one small chevron pointing down. */
export function DropdownChevronIcon({ className }: { className?: string }) {
  return <Mark icon={ChevronDown} className={className} />;
}

/** Start a new conversation with a compose mark, not a playback control. */
export function NewSessionIcon({ className }: { className?: string }) {
  return <Mark icon={SquarePen} className={className} />;
}

/**
 * A SOLID MARK DRAWS ITS STROKE ON TOP OF ITS FILL, so in the same box it carries far
 * more ink than an outline mark and reads a size too large beside one. It keeps the
 * box of its neighbours and draws its ink smaller. `scale` is its own CSS property,
 * so a caller's `translate` still applies.
 */
const SOLID = 'fill-current scale-80';

/** Play. Solid, because a hollow triangle at thumbnail size reads as a flaw. */
export function PlayIcon({ className }: { className?: string }) {
  return <Mark icon={Play} className={classes(SOLID, className)} />;
}

/** Stop — a solid square paired with Play's solid triangle. */
export function StopIcon({ className }: { className?: string }) {
  return <Mark icon={Square} className={classes(SOLID, className)} />;
}

/** Pause — the same solid weight as play, because they are one control. */
export function PauseIcon({ className }: { className?: string }) {
  return <Mark icon={Pause} className={classes(SOLID, className)} />;
}

/** More of the same, below: what "Load 12 more" does to the list. */
export function ArrowDownIcon({ className }: { className?: string }) {
  return <Mark icon={ArrowDown} className={className} />;
}

const KEY_ARROWS = { up: ArrowUp, down: ArrowDown, left: ArrowLeft, right: ArrowRight } as const;

/** An arrow KEY on a key cap: the key that it names, not a direction to go. */
export function KeyArrowIcon({
  direction,
  className,
}: {
  direction: keyof typeof KEY_ARROWS;
  className?: string;
}) {
  return <Mark icon={KEY_ARROWS[direction]} className={className} />;
}

/** Move one row of an ordered list up: it comes before the row above. */
export function MoveUpIcon({ className }: { className?: string }) {
  return <Mark icon={ChevronUp} className={className} />;
}

/** Move one row of an ordered list down: it comes after the row below. */
export function MoveDownIcon({ className }: { className?: string }) {
  return <Mark icon={ChevronDown} className={className} />;
}

/** Bring one not-yet-local thing down onto this machine. */
export function DownloadIcon({ className }: { className?: string }) {
  return <Mark icon={Download} className={className} />;
}

export function UploadIcon({ className }: { className?: string }) {
  return <Mark icon={Upload} className={className} />;
}

/** Out of here — a citation, a link, a thing that opens elsewhere. */
export function ArrowOutIcon({ className }: { className?: string }) {
  return <Mark icon={ArrowUpRight} className={className} />;
}

/**
 * SEND — named for the act, not the direction. This is the same `ArrowUp` the
 * sort header points with, and it is deliberately not called `ArrowUpIcon`: the
 * composer's primary control says "send", and a screen that names the job can
 * never end up drawing two marks for one verb. The character `↑` stood here
 * long after every other mark had moved — the control this app presses most,
 * wearing the body font's weight beside icons drawn at stroke 2.
 */
export function SendIcon({ className }: { className?: string }) {
  return <Mark icon={ArrowUp} className={className} />;
}
/** Add. Rotated 45° by its caller, it is the same stroke saying "close". */
export function PlusIcon({ className }: { className?: string }) {
  return <Mark icon={Plus} className={className} />;
}

/** Reduce a value, such as image zoom. */
export function MinusIcon({ className }: { className?: string }) {
  return <Mark icon={Minus} className={className} />;
}

/** Take a photo. */
export function PrintIcon({ className }: { className?: string }) {
  return <Mark icon={Printer} className={className} />;
}

export function ZoomIcon({ className }: { className?: string }) {
  return <Mark icon={ZoomIn} className={className} />;
}

export function CameraIcon({ className }: { className?: string }) {
  return <Mark icon={Camera} className={className} />;
}

export function RecordVideoIcon({ className }: { className?: string }) {
  return <Mark icon={Video} className={className} />;
}

export function RecordScreenIcon({ className }: { className?: string }) {
  return <Mark icon={MonitorDot} className={className} />;
}

/** A picture already taken. */
export function ImageIcon({ className }: { className?: string }) {
  return <Mark icon={Image} className={className} />;
}

/** Dictation. */
export function AgentIcon({ className }: { className?: string }) {
  return <Mark icon={Bot} className={className} />;
}

export function SubagentsIcon({ className }: { className?: string }) {
  return <Mark icon={Network} className={className} />;
}

export function SignInIcon({ className }: { className?: string }) {
  return <Mark icon={LogIn} className={className} />;
}

export function TestModelIcon({ className }: { className?: string }) {
  return <Mark icon={FlaskConical} className={className} />;
}

export function GenerationIcon({ className }: { className?: string }) {
  return <Mark icon={Box} className={className} />;
}

export function PackageIcon({ className }: { className?: string }) {
  return <Mark icon={Package} className={className} />;
}

export function DecisionIcon({ className }: { className?: string }) {
  return <Mark icon={Workflow} className={className} />;
}

export function TimerIcon({ className }: { className?: string }) {
  return <Mark icon={Timer} className={className} />;
}

export function MemoryIcon({ className }: { className?: string }) {
  return <Mark icon={MemoryStick} className={className} />;
}

export function EndVoiceIcon({ className }: { className?: string }) {
  return <Mark icon={Phone} className={`rotate-135 ${className ?? ''}`} />;
}

export function MicIcon({ className }: { className?: string }) {
  return <Mark icon={Mic} className={className} />;
}

/** A microphone that does not listen. */
export function MicOffIcon({ className }: { className?: string }) {
  return <Mark icon={MicOff} className={className} />;
}

/** Hands-free voice: a live, two-way conversation. */
export function LiveVoiceIcon({ className }: { className?: string }) {
  return <Mark icon={AudioLines} className={className} />;
}

/** Speech that plays now. */
export function SpeakerIcon({ className }: { className?: string }) {
  return <Mark icon={Volume2} className={className} />;
}

export function SpeakerMutedIcon({ className }: { className?: string }) {
  return <Mark icon={VolumeX} className={className} />;
}

export function ReplyIcon({ className }: { className?: string }) {
  return <Mark icon={Reply} className={className} />;
}

/** Take back what was just started — a drawing stroke, a line opened in a band. */
export function UndoIcon({ className }: { className?: string }) {
  return <Mark icon={Undo2} className={className} />;
}
/** Redo what undo took back. */
export function RedoIcon({ className }: { className?: string }) {
  return <Mark icon={Redo2} className={className} />;
}

// Match the pen's 20-unit ink span and 2-unit stroke in a 24-unit view box.
// The pointer, T and sliders have different built-in margins in Lucide.
function EditorGlyph({ icon: Icon, span, center = 12, middle = center, className }: {
  icon: LucideIcon;
  span: number;
  center?: number;
  /** The vertical center, when it differs from the horizontal one. */
  middle?: number;
  className?: string;
}) {
  const size = span * 24 / 20;
  return <Icon aria-hidden="true" className={className} viewBox={`${center - size / 2} ${middle - size / 2} ${size} ${size}`} strokeWidth={span / 10} />;
}

const PREVIEW_GLYPHS = {
  comment: { icon: MessageSquarePlus, span: 22, middle: 12.5 },
  select: { icon: SquareDashedMousePointer, span: 21, center: 12.5 },
  previous: { icon: ChevronLeft, span: 20 },
  next: { icon: ChevronRight, span: 20 },
  choose: { icon: ChevronDown, span: 20 },
  reset: { icon: Undo2, span: 19.5, center: 11.75, middle: 11.5 },
  settings: { icon: SlidersHorizontal, span: 20 },
  expand: { icon: Maximize2, span: 20 },
  collapse: { icon: Minimize2, span: 20 },
};

/** The marks of the bar under a visualization. Their ink has one size. The arrows are as large as elsewhere in the app. */
export function PreviewBarIcon({ name }: { name: keyof typeof PREVIEW_GLYPHS }) {
  return <EditorGlyph {...PREVIEW_GLYPHS[name]} className="size-(--icon-action) shrink-0" />;
}

export function SelectToolIcon({ className }: { className?: string }) {
  return <EditorGlyph icon={MousePointer2} span={17} center={12.5} className={className} />;
}

/** The editor pen. */
export function PenToolIcon({ className }: { className?: string }) {
  return <Mark icon={PenLine} className={className} />;
}

/** The editor tool that writes text on a picture. */
export function TextToolIcon({ className }: { className?: string }) {
  return <EditorGlyph icon={LetterA} span={16} className={className} />;
}

export function TextSizeIcon({ className }: { className?: string }) {
  return <EditorGlyph icon={Type} span={16} className={className} />;
}

export function EditTextIcon({ className }: { className?: string }) {
  return <Mark icon={TextCursor} className={className} />;
}

export function RedrawStrokeIcon({ className }: { className?: string }) {
  return <Mark icon={PenTool} className={className} />;
}

/** The editor tool that removes the marks it touches. */
export function EraserToolIcon({ className }: { className?: string }) {
  return <Mark icon={Eraser} className={className} />;
}

export function SaveIcon({ className }: { className?: string }) {
  return <Mark icon={Save} className={className} />;
}

/** Rename. */
export function PencilIcon({ className }: { className?: string }) {
  return <Mark icon={Pencil} className={className} />;
}

/** Keep only the part of a picture inside the frame. */
export function TrimIcon({ className }: { className?: string }) {
  return <Mark icon={Crop} className={className} />;
}

export function ReconnectIcon({ className }: { className?: string }) {
  return <Mark icon={Unplug} className={className} />;
}

export function ThinkingLevelIcon({ className }: { className?: string }) {
  return <Mark icon={Brain} className={className} />;
}

/** Authorize access to an account. */
export function AccountKeyIcon({ className }: { className?: string }) {
  return <Mark icon={KeyRound} className={className} />;
}

/** Delete. The row swipe's own mark, and the only way "delete" is ever drawn. */
export function TrashIcon({ className }: { className?: string }) {
  return <Mark icon={Trash2} className={className} />;
}

/** A pinned session: the pin is filled; the verb to pin is an outline. */
export function PinIcon({ filled = false, className }: { filled?: boolean; className?: string }) {
  return (
    <Mark
      icon={Pin}
      fill={filled ? 'currentColor' : 'none'}
      className={classes(filled ? 'text-accent stroke-accent-edge' : 'stroke-current', className)}
    />
  );
}

/**
 * A dot: one filled accent circle. The memory overlay is closed to this dot. The fill is
 * explicit for native webviews, as on the filled favorite.
 */
export function DotIcon({ className }: { className?: string }) {
  return <Mark icon={Circle} fill="currentColor" className={classes('text-accent', className)} />;
}

/** Which way a table is sorted, and that it can be sorted at all. */
export function SortIcon({ dir, className }: { dir?: 'asc' | 'desc'; className?: string }) {
  if (dir === 'asc') return <Mark icon={ArrowUp} className={className} />;
  if (dir === 'desc') return <Mark icon={ArrowDown} className={className} />;
  return <Mark icon={ChevronsUpDown} className={className} />;
}

/**
 * WHERE a machine answers: a globe, because the choice this opens is a ROUTE —
 * tailnet, LAN or loopback — and not a name or a rank.
 */
export function McpIcon({ className }: { className?: string }) {
  return <Mark icon={PlugZap} className={className} />;
}

export function AddressIcon({ className }: { className?: string }) {
  return <Mark icon={Globe} className={className} />;
}

/**
 * A project: a folder, because a project in this app IS a directory on a
 * machine, and the shape is what separates "a place on disk" from a document.
 */
export function ProjectsIcon({ className }: { className?: string }) {
  return <Mark icon={Folder} className={className} />;
}

export function CodeIcon({ className }: { className?: string }) {
  return <Mark icon={CodeXml} className={className} />;
}

/** Make a group: rows under one heading, because a group is a band in the list, not a folder. */
export function NewSpaceIcon({ className }: { className?: string }) {
  return <Mark icon={LayoutList} className={className} />;
}

/** Make a folder: the project's own mark, taking the add stroke inside it. */
export function FolderPlusIcon({ className }: { className?: string }) {
  return <Mark icon={FolderPlus} className={className} />;
}

/**
 * PUT AWAY: a box with its lid on, because an archived session or group is still kept —
 * it is out of the lists, not deleted (the bin is `TrashIcon`).
 */
export function ArchiveIcon({ className }: { className?: string }) {
  return <Mark icon={Archive} className={className} />;
}

export function PipetteIcon({ className }: { className?: string }) {
  return <Mark icon={Pipette} className={className} />;
}

/**
 * The palette a colour is chosen from: a book of swatches, because the choice is
 * eight filled tiles and not a painter's tools.
 */
export function PaletteIcon({ className }: { className?: string }) {
  return <Mark icon={SwatchBook} className={className} />;
}

/** A fork of a conversation: one trunk with a branch leaving it. */
export function ForkIcon({ className }: { className?: string }) {
  return <Mark icon={GitFork} className={className} />;
}

/** Work in flight inside a graphical control: one open circle that turns. */
export function LoadingIcon({ className }: { className?: string }) {
  return (
    <Mark icon={LoaderCircle} className={classes('animate-spin motion-reduce:animate-none', className)} />
  );
}

export function VisibilityIcon({ shown, className }: { shown: boolean; className?: string }) {
  return <Mark icon={shown ? Eye : EyeOff} className={className} />;
}

/** Re-read a live collection. The same arrows turn while that read is in flight. */
export function RefreshIcon({ isBusy = false, className }: { isBusy?: boolean; className?: string }) {
  return (
    <Mark
      icon={RefreshCw}
      className={classes(isBusy && 'animate-spin motion-reduce:animate-none', className)}
    />
  );
}
export function SettingsIcon({ className }: { className?: string }) {
  return <Mark icon={Settings} className={className} />;
}

/** How a list is shown: its sort, filter and fold. */
export function ViewOptionsIcon({ className }: { className?: string }) {
  return <Mark icon={SlidersHorizontal} className={className} />;
}

/** The desk's sidebar, as the one glyph every desktop app uses for putting it away. */
export function SidebarIcon({ className }: { className?: string }) {
  return <Mark icon={PanelLeft} className={className} />;
}

/** The live apps of a session, as a grid of tiles. */
export function AppsIcon({ className }: { className?: string }) {
  return <Mark icon={LayoutGrid} className={className} />;
}

/** Full screen: the app grows from its place to the whole session. */
export function FullScreenIcon({ className }: { className?: string }) {
  return <Mark icon={Maximize2} className={className} />;
}

/** A timeline: one bar for each lane, each from its own start. */
export function TimelineIcon({ className }: { className?: string }) {
  return <Mark icon={ChartGantt} className={className} />;
}

/** The debug log of an app: lines of text with marks at their start. */
export function LogIcon({ className }: { className?: string }) {
  return <Mark icon={Logs} className={className} />;
}

/** Two panes, one under the other. */
export function StackedIcon({ className }: { className?: string }) {
  return <Mark icon={Rows2} className={className} />;
}

/** Two pictures next to each other. */
export function SideBySideIcon({ className }: { className?: string }) {
  return <Mark icon={Columns2} className={className} />;
}

/** A diff drawn as one column: old and new lines one under the other. */
export function UnifiedDiffIcon({ className }: { className?: string }) {
  return <Mark icon={Rows3} className={className} />;
}

/** Long lines continue on the next row, not past the edge. */
export function WrapIcon({ className }: { className?: string }) {
  return <Mark icon={TextWrap} className={className} />;
}

export function DragHandleIcon({ className }: { className?: string }) {
  return <Mark icon={GripVertical} className={className} />;
}

/** More commands, in a menu. */
export function MoreIcon({ className }: { className?: string }) {
  return <Mark icon={Ellipsis} className={className} />;
}

/** Narrow what shows. */
export function FilterIcon({ className }: { className?: string }) {
  return <Mark icon={ListFilter} className={className} />;
}

export function ListIcon({ className }: { className?: string }) {
  return <Mark icon={List} className={className} />;
}

/** Every file folds to its header. */
export function CollapseAllIcon({ className }: { className?: string }) {
  return <Mark icon={ChevronsDownUp} className={className} />;
}

/** Every file opens again. */
export function ExpandAllIcon({ className }: { className?: string }) {
  return <Mark icon={ChevronsUpDown} className={className} />;
}

/** The files of a change as a tree of folders. */
export function FileTreeIcon({ className }: { className?: string }) {
  return <Mark icon={FolderTree} className={className} />;
}

/** One picture split by a line that moves: the old part on one side, the new on the other. */
export function SwipeIcon({ className }: { className?: string }) {
  return <Mark icon={SquareSplitHorizontal} className={className} />;
}

/** The handle of a swipe line: it moves left and right. */
export function SwipeHandleIcon({ className }: { className?: string }) {
  return <Mark icon={ChevronsLeftRight} className={className} />;
}

/** The side panel of live views, on the edge where it opens. */
export function LivePanelIcon({ className }: { className?: string }) {
  return <Mark icon={PanelRight} className={className} />;
}

/** REASONING EFFORT — a brain. The slider beside it already draws the rank. */
export function ReasoningIcon({ className }: { className?: string }) {
  return <Mark icon={Brain} className={className} />;
}

/**
 * THINKING — a speech bubble with dots: a model at work on its words.
 */
export function ThinkingIcon({ className }: { className?: string }) {
  return <Mark icon={MessageSquareMore} className={className} />;
}

/** FAST — the low-latency mode. The bolt is that word in every product. */
export function FastIcon({ className }: { className?: string }) {
  return <Mark icon={Zap} className={className} />;
}

/**
 * Something did not arrive: a picture that failed to fetch, a tile whose bytes
 * never came. A bang inside the same triangle the warning banners use, so the
 * failed state of a thumbnail is recognisable at 14px without a word.
 */
export function AlertIcon({ className }: { className?: string }) {
  return <Mark icon={TriangleAlert} className={className} />;
}

/**
 * Overflow — "more actions." Three dots STACKED down the optical centre, the kebab
 * every mobile row, row-side menu and title band is opened with. Dots laid ACROSS
 * beside a title read as "typing" or "truncated text", which is what a project header
 * and a group band looked like (BLO-167), and the session header's own trailing rail
 * wore that across-laid mark until a reader asked for the dots to turn the other way.
 * The `⋯` glyph this replaces is a MATH symbol (U+22EF): it sits on the cap-height
 * line, never the centre, and at small sizes it is a dash.
 */
export function DotsIcon({ className }: { className?: string }) {
  return <Mark icon={EllipsisVertical} className={className} />;
}

/**
 * COPY. Two sheets, one over the other — the mark every clipboard control in
 * the world wears, so it needs no label to be understood.
 *
 * It replaces the `#` that used to lead the session id: `#` says "this is an
 * identifier", never "press me and it lands on your clipboard", and a chip whose
 * whole verb is copying must SHOW that verb.
 */
export function CopyIcon({ className }: { className?: string }) {
  return <Mark icon={Copy} className={className} />;
}

/** Hand a picture to the platform share sheet. */
export function ShareIcon({ className }: { className?: string }) {
  return <Mark icon={Share2} className={className} />;
}

/** Picking several rows: a dashed selection frame and a pointer, not the tick that accepts. */
export function SelectIcon({ className }: { className?: string }) {
  return <Mark icon={SquareDashedMousePointer} className={className} />;
}

/** DONE. The tick that answers a press — the copy chip's second face. */
export function CheckIcon({ className }: { className?: string }) {
  return <Mark icon={Check} className={className} />;
}

/**
 * THE STATUS COLUMN — one ring, six interiors. These six are a SET and are used
 * as one: a live view paints a column of them, and the column is legible because
 * every mark is the same 20-unit circle and only what sits inside it changes.
 * They are the only marks in this file chosen for each other rather than for the
 * control they lead, and the TUI paints their glyph twins in the same order.
 */
export function CircleCheckIcon({ className }: { className?: string }) {
  return <Mark icon={CircleCheck} className={className} />;
}

/** Failed — the ring with the cross the close control uses. */
export function CircleXIcon({ className }: { className?: string }) {
  return <Mark icon={CircleX} className={className} />;
}

/** Running, now: the ring with something alive at its centre. */
export function CircleDotIcon({ className }: { className?: string }) {
  return <Mark icon={CircleDot} className={className} />;
}

/** Queued — the ring drawn as a dashed outline, because nothing has happened yet. */
export function CircleDashedIcon({ className }: { className?: string }) {
  return <Mark icon={CircleDashed} className={className} />;
}

/**
 * Stopped before it finished — cancelled, or interrupted. The ring struck
 * through, because the work is neither done nor wrong and a cross would call it
 * a failure the reader then has to go and disprove.
 */
export function CircleSlashIcon({ className }: { className?: string }) {
  return <Mark icon={CircleSlash} className={className} />;
}
/** A warning that belongs in the status column, where the triangle would not fit the ring. */
export function CircleAlertIcon({ className }: { className?: string }) {
  return <Mark icon={CircleAlert} className={className} />;
}

/** The change recorded for one review file. */
export function DiffChangeIcon({
  kind,
  className,
}: {
  kind: 'added' | 'deleted' | 'modified' | 'renamed';
  className?: string;
}) {
  const icons = { added: SquarePlus, deleted: SquareMinus, modified: SquareDot, renamed: SquareChevronRight };
  return <Mark icon={icons[kind]} className={className} />;
}
/** Whitespace changes in a review. */
export function WhitespaceIcon({ className }: { className?: string }) {
  return <Mark icon={Pilcrow} className={className} />;
}
/** Test files in a review, crossed out: the press hides them. */
export function TestFilesIcon({ className }: { className?: string }) {
  return <Mark icon={FlaskConicalOff} className={className} />;
}

/** The mark of a file type, from the end of its name. */
function fileTypeMark(path: string): LucideIcon {
  if (path.endsWith('/')) return Folder;
  const name = path.slice(path.lastIndexOf('/') + 1).toLowerCase();
  if (/^(dockerfile|containerfile)$|^docker-compose\.|^compose\.ya?ml$|\.dockerfile$/.test(name)) return Container;
  if (/\.lock$|^package-lock\.json$|-lock\.ya?ml$/.test(name)) return FileLock;
  if (/^\.env(\.|$)|\.(pem|key|crt|cer|p12|pfx|pub|asc|gpg)$/.test(name)) return FileKey;
  if (/^\.(git|docker|npm|prettier|eslint|editor)\w*$|\.(ini|conf|cfg|config|properties)$|^(makefile|justfile|\.?config\..*)$/.test(name)) return FileCog;
  if (/\.(png|jpe?g|gif|webp|svg|avif|bmp|ico|heic|tiff?)$/.test(name)) return Image;
  if (/\.(mp4|mov|webm|mkv|avi|m4v)$/.test(name)) return Video;
  if (/\.(mp3|wav|m4a|ogg|opus|flac|aac)$/.test(name)) return Music;
  if (/\.(zip|tar|gz|tgz|bz2|xz|zst|7z|rar|jar|whl)$/.test(name)) return FileArchive;
  if (/\.(csv|tsv|xlsx?|ods|parquet)$/.test(name)) return FileSpreadsheet;
  if (/\.(diff|patch)$/.test(name)) return FileDiffMark;
  if (/\.(ttf|otf|woff2?)$/.test(name)) return FileType;
  if (/\.(md|mdx|txt|rst|adoc|pdf|org|log)$|^(readme|license|changelog|notice)(\.|$)/.test(name)) return FileText;
  if (/\.(json|jsonc|json5|edn|ya?ml|toml|xml|plist)$/.test(name)) return FileBraces;
  if (/\.(sh|bash|zsh|fish|ps1|bat|cmd|nu)$/.test(name)) return FileTerminal;
  if (/\.(sql|sqlite3?|db|duckdb)$/.test(name)) return Database;
  if (/\.(bin|dat|exe|dll|so|dylib|wasm|o|a)$/.test(name)) return File;
  return FileCode2;
}

/** A comment of the reader on lines of a file. */
export function MessageIcon({ className }: { className?: string }) {
  return <Mark icon={MessageSquarePlus} className={className} />;
}

/** A review tree shows the file type separately from its change status. */
export function ReviewFileIcon({ path, className }: { path: string; className?: string }) {
  return <Mark icon={fileTypeMark(path)} className={className} />;
}

/** The type of a file in a link, a tab or a path. */
export function FileTypeIcon({ path, className }: { path: string; className?: string }) {
  return <Mark icon={fileTypeMark(path)} className={className} />;
}

const MODALITY_MARKS: Record<string, LucideIcon> = { text: Type, image: Image, pdf: FileText, audio: AudioLines, video: Video };

/** One kind of input a model reads: text, image, pdf, audio or video. Nothing for another kind. */
export function ModalityIcon({ kind, className }: { kind: string; className?: string }) {
  const icon = MODALITY_MARKS[kind];
  return icon ? <Mark icon={icon} className={className} /> : null;
}

/** A link to a web page that is not on GitHub. */
export function WebLinkIcon({ className }: { className?: string }) {
  return <Mark icon={Globe} className={className} />;
}

/**
 * The GitHub mark (Octicons `mark-github`, MIT). Lucide has no brand marks. It sits
 * in a link to GitHub, which already names the target, so it is decoration.
 */
export function GitHubMark({ className }: { className?: string }) {
  return (
    <svg
      viewBox="0 0 16 16"
      aria-hidden="true"
      fill="currentColor"
      className={classes('shrink-0', !NAMES_A_SIZE.test(className ?? '') && iconSize.row, className)}
    >
      <path d="M8 0c4.42 0 8 3.58 8 8a8.013 8.013 0 0 1-5.45 7.59c-.4.08-.55-.17-.55-.38 0-.27.01-1.13.01-2.2 0-.75-.25-1.23-.54-1.48 1.78-.2 3.65-.88 3.65-3.95 0-.88-.31-1.59-.82-2.15.08-.2.36-1.02-.08-2.12 0 0-.67-.22-2.2.82-.64-.18-1.32-.27-2-.27-.68 0-1.36.09-2 .27-1.53-1.03-2.2-.82-2.2-.82-.44 1.1-.16 1.92-.08 2.12-.51.56-.82 1.28-.82 2.15 0 3.06 1.86 3.75 3.64 3.95-.23.2-.44.55-.51 1.07-.46.21-1.61.55-2.33-.66-.15-.24-.6-.83-1.23-.82-.67.01-.27.38.01.53.34.19.73.9.82 1.13.16.45.68 1.31 2.69.94 0 .67.01 1.3.01 1.49 0 .21-.15.45-.55.38A7.995 7.995 0 0 1 0 8c0-4.42 3.58-8 8-8Z" />
    </svg>
  );
}
/** The previous path points to the new path after a rename. */
export function RenameArrowIcon({ className }: { className?: string }) {
  return <Mark icon={ArrowRight} className={className} />;
}

/** Pictures for app declarations; names and defaults come from the contract. */
const APP_MARKS: Record<ViewAppIcon, LucideIcon> = {
  app: LayoutGrid,
  review: FileDiff,
  code: CodeXml,
  terminal: SquareTerminal,
  files: Folder,
  search: Search,
  git: GitCommitHorizontal,
  branch: GitBranch,
  checklist: ListChecks,
  chart: ChartNoAxesColumn,
  dashboard: PanelsTopLeft,
  activity: Activity,
  calendar: CalendarDays,
  clock: Clock,
  mail: Mail,
  chat: MessageSquareMore,
  users: Users,
  globe: Globe,
  database: Database,
  cloud: Cloud,
  server: Server,
  shield: Shield,
  lock: LockKeyhole,
  key: KeyRound,
  settings: Settings,
  tools: Wrench,
  rocket: Rocket,
  flask: FlaskConical,
  music: Music,
  image: Image,
  book: BookOpen,
  lightning: Zap,
  board: SquareKanban,
};

const pluginMarks = new Map<string, LucideIcon>(Object.entries(APP_MARKS));
pluginMarks.set('kanban', SquareKanban);
pluginMarks.set('notes', FileText);

export function PluginIcon({ name, path, className }: { name: string; path?: string; className?: string }) {
  // Package previews are untrusted. Only render a bounded path as a React attribute.
  if (typeof path === 'string' && path.length >= 4 && path.length <= 2048 &&
      /^[Mm][MmZzLlHhVvCcSsQqTtAa0-9., +-]+$/.test(path)) {
    return <svg viewBox="0 0 32 32" className={className} aria-hidden="true">
      <path fill="currentColor" d={path} />
    </svg>;
  }
  return <Mark icon={pluginMarks.get(name) ?? LayoutGrid} className={className} />;
}

export function AppIcon({ name, className }: { name?: ViewAppIcon; className?: string }) {
  return <Mark icon={APP_MARKS[appIconName(name)]} className={className} />;
}


export function FlipIcon() {
  return <Mark icon={FlipHorizontal} className="size-(--icon-row)" />;
}

export function FlipVerticalIcon() {
  return <Mark icon={FlipVertical} className="size-(--icon-row)" />;
}

export function RotateLeftIcon() {
  return <Mark icon={RotateCcw} className="size-(--icon-row)" />;
}
