/**
 * The items of a live `canvas`: a card, a shape, a sticky note, a frame and a text.
 * The layout gives each item its box, and the item draws its face in it. The mark of
 * its discussion stands at its corner.
 * The colours come from the `--cv-*` paints of the style sheet.
 */

import { iconSize } from '@/components/ui/classes';
import { memo, useState, type CSSProperties, type ReactNode } from 'react';

import { Button } from '@/components/ui/button';
import { cn } from '@/lib/utils';
import { pictureFacts, pictureSource } from '../lib/app-image';
import {
  canvasItemMinHeight,
  canvasShapeDetail,
  canvasShapeCorner,
  canvasShapePath,
  type CanvasBox,
} from '../lib/canvas';
import type {
  LiveCanvasCard,
  LiveCanvasPicture,
} from '../lib/live-view';
import type {
  ViewCanvasLine,
  ViewCanvasMedia,
  ViewCanvasShape,
  ViewCanvasSize,
  ViewTone,
} from '../lib/wire.generated';
import { Markdown } from './Markdown';
import { AppIcon, CheckIcon, ImageIcon, PencilIcon, PlayIcon, PlusIcon, SpeakerIcon } from './icons';

// Keep the comment mark above the item as it grows against the camera.
const CANVAS_COMMENT_CLASS =
  'absolute -right-2.5 bottom-[calc(100%+2px)] z-10 flex items-center text-[color:var(--cv-ink)] hover:text-accent-ink aria-expanded:text-accent-ink focus-visible:outline-(length:--vis-focus-width) focus-visible:outline-offset-(--vis-focus-width) focus-visible:outline-accent-edge motion-reduce:transition-none origin-[calc(100%-0.625rem)_100%] scale-[var(--cv-mark,1)] after:absolute after:left-1/2 after:top-1/2 after:min-h-full after:min-w-full after:w-[calc(44px*var(--cv-hit,1))] after:h-[calc(44px*var(--cv-hit,1))] after:-translate-x-1/2 after:-translate-y-1/2 mouse:after:w-[calc(24px*var(--cv-hit,1))] mouse:after:h-[calc(24px*var(--cv-hit,1))]';

// Show the add mark on focus, hover, or while the person adds comments.
const CANVAS_ADD_COMMENT_CLASS =
  'pointer-events-none size-5 justify-center opacity-0 transition-opacity aria-expanded:pointer-events-auto aria-expanded:opacity-100 focus-visible:pointer-events-auto focus-visible:opacity-100 [[data-canvas][data-commenting=true]_&]:pointer-events-auto [[data-canvas][data-commenting=true]_&]:opacity-100 mouse:group-hover/item:pointer-events-auto mouse:group-hover/item:opacity-100';

// Keep the comment count visible.
const CANVAS_COMMENTS_CLASS =
  'h-5 min-w-5 gap-(--layout-xs) justify-center face-app type-media-caption emphasis-strong figures-table transition-colors';

// The selection surface follows the shape of the item.
const CANVAS_SELECT_CLASS =
  'absolute inset-0 hover:bg-white/5 focus-visible:outline-(length:--vis-focus-width) focus-visible:outline-offset-(--vis-focus-width) focus-visible:outline-accent-edge transition-colors motion-reduce:transition-none';

/** The mark of a tone, with its word for a screen reader. */
export type CanvasToneMark = (tone: ViewTone, className?: string) => ReactNode;

const TITLE = 'text-[color:var(--cv-title)]';
const TEXT = 'text-[color:var(--cv-text)]';
const HINT = 'text-[color:var(--cv-hint)]';
const INK = 'text-[color:var(--cv-ink)]';
/**
 * The part of an item that a far camera hides: only the title stays readable.
 *
 * The board variants select the frame by its attributes and not as a Tailwind group,
 * and the words fade out instead of becoming invisible. A group variant, and an
 * inherited property such as `visibility`, make the browser style each element of the
 * board again, so a board with many words stops for a large part of a second. Only the
 * controls in the faded words become invisible: they take no press and no keyboard focus.
 * Each control kind has its own rule, because one `:is()` rule styles the board again.
 * The scroll areas of tables and code keep their focus: they do no action, and to hide
 * them styles each word of their code again.
 */
const NEAR =
  '[[data-canvas][data-far=true]_&]:opacity-0 [[data-canvas][data-far=true]_&_a]:invisible [[data-canvas][data-far=true]_&_button]:invisible [[data-canvas][data-far=true]_&_summary]:invisible [[data-canvas][data-far=true]_&_audio]:invisible [[data-canvas][data-far=true]_&_video]:invisible [[data-canvas][data-far=true]_&_[data-canvas-control]]:invisible';
/**
 * The words of an item move in a bounce and in a shake. The border stands still, so
 * each arrow stays on it.
 */
const MOVES =
  'group-data-[motion=bounce]/item:animate-canvas-bounce group-data-[motion=shake]/item:animate-canvas-shake motion-reduce:animate-none';

/** The words of a card or a note by its size. */
const TITLE_SIZE: Record<ViewCanvasSize, string> = {
  small: 'type-media-detail',
  medium: 'type-media-copy',
  large: 'type-media-title',
};
const PAD: Record<ViewCanvasSize, string> = {
  small: 'px-(--layout-control) py-(--layout-sm)',
  medium: 'px-(--layout-md) py-(--layout-control)',
  large: 'px-(--layout-lg) py-(--layout-wide)',
};
/** A `text` item is a heading: its size is the size of its words. */
const HEADING_SIZE: Record<ViewCanvasSize, string> = {
  small: 'type-media-copy emphasis-heading',
  medium: 'type-media-title emphasis-heading',
  large: 'type-display emphasis-strong',
};

/** The stroke of a shape outline for each line of a border. */
const OUTLINE: Record<ViewCanvasLine, { width: number; dash?: string; isRound?: boolean }> = {
  solid: { width: 1 },
  dashed: { width: 1, dash: '6 4' },
  dotted: { width: 1.5, dash: '0.01 4', isRound: true },
  double: { width: 3 },
  thick: { width: 2 },
  none: { width: 0 },
};

/**
 * The side inset is a part of the width. The top and bottom rows grow with the
 * content row so that its corners stay inside the outline as the content wraps.
 */
const SHAPE_ROOM: Record<ViewCanvasShape, { x: number; top: number; bottom: number }> = {
  rectangle: { x: 0.08, top: 0, bottom: 0 },
  rounded: { x: 0.08, top: 0, bottom: 0 },
  pill: { x: 0.16, top: 0.22, bottom: 0.22 },
  ellipse: { x: 0.16, top: 0.22, bottom: 0.22 },
  diamond: { x: 0.26, top: 0.56, bottom: 0.56 },
  hexagon: { x: 0.22, top: 0, bottom: 0 },
  parallelogram: { x: 0.22, top: 0, bottom: 0 },
  cylinder: { x: 0.08, top: 0.27, bottom: 0.2 },
  document: { x: 0.08, top: 0, bottom: 0.24 },
};

/**
 * A picture. On the top edge of a box it fills the width; a loose picture, in an
 * item with no box edge at the top, has its own border.
 */
function ItemPicture({ picture, isLoose = false }: { picture: LiveCanvasPicture; isLoose?: boolean }) {
  const src = pictureSource(picture);
  const ratio =
    picture.width && picture.height
      ? Math.min(2.4, Math.max(1, picture.width / picture.height))
      : 16 / 9;
  const edge = isLoose ? 'mt-(--layout-sm) w-full border' : 'border-b';
  if (!src) {
    return (
      <span
        className={`flex items-center gap-(--layout-compact) ${edge} border-[var(--cv-edge)] px-(--layout-md) py-(--layout-sm) text-left type-media-caption ${HINT}`}
      >
        <ImageIcon className="size-(--vis-icon-row) shrink-0" />
        <span className="min-w-0 truncate">{picture.alt}</span>
        <span className="ml-auto shrink-0 face-app figures-table">{pictureFacts(picture)}</span>
      </span>
    );
  }
  return (
    <span
      className={`block overflow-hidden ${edge} border-[var(--cv-edge)] bg-panel-2`}
      style={{ aspectRatio: ratio }}
    >
      <img
        src={src}
        alt={picture.alt}
        draggable={false}
        className={`block h-full w-full ${picture.fit === 'contain' ? 'object-contain' : 'object-cover'}`}
      />
    </span>
  );
}

/**
 * A video or a sound. Before the person presses Play, the item holds only a plate
 * with the words of the media: no request leaves the app.
 */
function ItemMedia({ media }: { media: ViewCanvasMedia }) {
  return <MediaPlayer key={JSON.stringify([media.kind, media.url])} media={media} />;
}

function startPlayback(player: HTMLMediaElement | null) {
  // If the device blocks playback, the native controls stay available.
  if (player?.paused) void player.play()?.catch(() => undefined);
}

function MediaPlayer({ media }: { media: ViewCanvasMedia }) {
  const [isStarted, setIsStarted] = useState(false);
  const isVideo = media.kind === 'video';
  const frame = cn('pointer-events-auto mt-(--layout-sm) w-full border border-field-edge', isVideo ? 'aspect-video bg-black' : 'h-8');
  if (isStarted) {
    return isVideo ? (
      <video
        data-canvas-control=""
        src={media.url}
        aria-label={media.alt}
        className={cn('block', frame)}
        controls
        ref={startPlayback}
        playsInline
      />
    ) : (
      <audio data-canvas-control="" src={media.url} aria-label={media.alt} className={cn('block', frame)} controls ref={startPlayback} />
    );
  }
  const playFrame = cn(frame, isVideo ? 'justify-center text-media-overlay' : ['gap-(--layout-gap) px-(--layout-sm)', TEXT]);
  return (
    <Button
      type="button"
      data-canvas-control=""
      data-canvas-media={media.kind}
      aria-label={`Play the ${isVideo ? 'video' : 'sound'}: ${media.alt}`}
      variant="plain"
      nativeClick
      // The play action fills the media frame before playback starts.
      className={cn('group/media relative flex items-center text-left', playFrame)}
      onClick={() => setIsStarted(true)}
    >
      <span
        aria-hidden="true"
        className={`flex shrink-0 items-center justify-center border border-field-edge transition-transform group-hover/media:scale-110 motion-reduce:transition-none ${
          isVideo ? 'size-9' : 'size-5'
        }`}
      >
        <PlayIcon className={isVideo ? iconSize.row : iconSize.mark} />
      </span>
      <span
        className={
          isVideo
            ? 'absolute inset-x-0 bottom-0 truncate px-(--layout-sm) py-(--layout-xs) type-media-caption text-media-overlay/80'
            : 'min-w-0 flex-1 truncate type-media-caption'
        }
      >
        {media.alt}
      </span>
      {!isVideo && <SpeakerIcon className={`size-(--vis-icon-row) shrink-0 ${HINT}`} />}
    </Button>
  );
}

/** The work that is done, as a bar. */
function ItemProgress({ value, className }: { value: number; className: string }) {
  const percent = Math.round(value * 100);
  return (
    <span
      role="progressbar"
      aria-label="Progress"
      aria-valuemin={0}
      aria-valuemax={100}
      aria-valuenow={percent}
      className={`block overflow-hidden bg-[var(--cv-tint)] ${className}`}
    >
      <span className="block h-full bg-[var(--cv-ink)]" style={{ width: `${percent}%` }} />
    </span>
  );
}

/** What the discussion of an item holds: a saved draft, open messages, or only resolved ones. */
export type CanvasTalkState = 'draft' | 'open' | 'resolved';

const TALK_WORD: Record<CanvasTalkState, string> = {
  draft: 'with a saved draft',
  open: 'open',
  resolved: 'resolved',
};

/** Align the mark with the right side of the shape, but keep it above the content. */
function cornerOf(card: LiveCanvasCard, box: CanvasBox): CSSProperties {
  const at = canvasShapeCorner(card.shape, box.width, box.height);
  return { right: box.width - at.x - 10 };
}

/**
 * The discussion of an item, at its corner. With messages it shows their count and
 * the state by its icon. Without messages it is the control that starts a comment:
 * it shows under a pointer, with the keyboard, and while the person adds comments.
 */
function TalkMark({
  title,
  count,
  state,
  isOpen,
  onOpen,
  corner,
}: {
  title: string;
  count: number;
  state?: CanvasTalkState;
  isOpen: boolean;
  onOpen: () => void;
  /** The corner of a shape: its outline, not the empty corner of its box. */
  corner?: CSSProperties;
}) {
  if (!state) {
    return (
      <Button
        type="button"
        data-canvas-talk="add"
        aria-label={`Comment on ${title}`}
        title="Comment"
        aria-expanded={isOpen}
        variant="plain"
        nativeClick
        className={cn(CANVAS_COMMENT_CLASS, CANVAS_ADD_COMMENT_CLASS)}
        style={corner}
        onClick={onOpen}
      >
        <PlusIcon className="size-(--vis-icon-action)" />
      </Button>
    );
  }
  return (
    <Button
      type="button"
      data-canvas-talk={state}
      aria-label={`${count} ${count === 1 ? 'comment' : 'comments'} on ${title}, ${TALK_WORD[state]}`}
      title="Comments"
      aria-expanded={isOpen}
      variant="plain"
      nativeClick
      className={cn(CANVAS_COMMENT_CLASS, CANVAS_COMMENTS_CLASS)}
      style={corner}
      onClick={onOpen}
    >
      {state === 'resolved' ? (
        <CheckIcon className="size-(--vis-icon-mark)" />
      ) : state === 'draft' ? (
        <PencilIcon className="size-(--vis-icon-mark)" />
      ) : (
        <AppIcon name="chat" className="size-(--vis-icon-mark)" />
      )}
      {count}
    </Button>
  );
}

function Badges({ badges }: { badges: string[] }) {
  if (badges.length === 0) return null;
  return (
    <span className="mt-(--layout-sm) flex flex-wrap gap-(--layout-xs)">
      {badges.map((badge) => (
        <span
          key={badge}
          className={`min-w-0 max-w-full border border-[var(--cv-edge)] px-(--layout-compact) face-app type-media-caption [overflow-wrap:anywhere] ${HINT}`}
        >
          {badge}
        </span>
      ))}
    </span>
  );
}

/**
 * The one line that a far camera can still read. It lies over the item and takes no
 * room, so the item keeps the height that the layout measured.
 */
function FarTitle({
  card,
  mark,
  place = 'px-(--layout-md)',
  titleClass = TITLE,
}: {
  card: LiveCanvasCard;
  mark: CanvasToneMark;
  place?: string;
  titleClass?: string;
}) {
  // A shape and a small item are narrow: smaller words keep the title whole.
  const isTight = card.kind === 'shape' || card.size === 'small';
  return (
    <span
      aria-hidden="true"
      className={`absolute inset-0 hidden items-center overflow-hidden [[data-canvas][data-far=true]_&]:flex ${isTight ? 'gap-(--layout-gap)' : 'gap-(--layout-md)'} ${place}`}
    >
      {card.icon && <AppIcon name={card.icon} className={`shrink-0 ${iconSize.action} ${INK}`} />}
      {card.tone && mark(card.tone, iconSize.action)}
      <span
        className={`min-w-0 truncate emphasis-heading ${isTight ? 'type-canvas-title rhythm-canvas' : 'type-display'} ${titleClass}`}
      >
        {card.title}
      </span>
    </span>
  );
}

function ItemMeta({ meta, className }: { meta: string; className: string }) {
  return <span className={`min-w-0 truncate face-app type-media-caption figures-table ${HINT} ${className}`}>{meta}</span>;
}

/** The title line of a card, a note or a frame: icon, tone, title, meta. */
function Heading({
  card,
  mark,
  titleClass,
}: {
  card: LiveCanvasCard;
  mark: CanvasToneMark;
  titleClass: string;
}) {
  return (
    <span className="flex min-w-0 items-center gap-(--layout-compact)">
      {card.icon && <AppIcon name={card.icon} className={`size-(--vis-icon-row) shrink-0 ${INK}`} />}
      {card.tone && mark(card.tone)}
      <span className={`min-w-0 truncate emphasis-heading ${titleClass}`}>{card.title}</span>
      {card.meta && <ItemMeta meta={card.meta} className="ml-auto max-w-[45%] pl-(--layout-sm)" />}
    </span>
  );
}

/**
 * The body of an item: Markdown, rendered as a message of the session. The item lets
 * a press go through to the board, but a link or a button in the body takes it.
 */
function ItemText({ text, className = TEXT }: { text: string; className?: string }) {
  return (
    <div
      data-canvas-text=""
      className={`mt-(--layout-xs) min-w-0 [overflow-wrap:anywhere] [&_a]:pointer-events-auto [&_button]:pointer-events-auto ${className}`}
    >
      <Markdown compact nested>
        {text}
      </Markdown>
    </div>
  );
}

function CardFace({ card, mark }: { card: LiveCanvasCard; mark: CanvasToneMark }) {
  return (
    <>
      {/* A picture reads at each distance, so a far camera keeps it. */}
      {card.picture && <ItemPicture picture={card.picture} />}
      <span className="relative block">
        <span className={`block ${PAD[card.size]} ${MOVES}`}>
          <span className={`block ${NEAR}`}>
            <Heading card={card} mark={mark} titleClass={`${TITLE_SIZE[card.size]} ${TITLE}`} />
            {card.text && <ItemText text={card.text} />}
          </span>
          {card.media && <ItemMedia media={card.media} />}
          <span className={`block ${NEAR}`}><Badges badges={card.badges} /></span>
        </span>
        <FarTitle card={card} mark={mark} place={card.media ? 'items-start px-(--layout-md) pt-(--layout-sm)' : undefined} />
      </span>
      {card.progress !== undefined && (
        <span className="absolute inset-x-0 bottom-0 block">
          <ItemProgress value={card.progress} className="h-[3px]" />
        </span>
      )}
    </>
  );
}

/** A sticky note: a sheet of the colour with a folded corner. */
function NoteFace({ card, mark }: { card: LiveCanvasCard; mark: CanvasToneMark }) {
  const fold = 14;
  return (
    <>
      <span
        aria-hidden="true"
        className="absolute inset-0 bg-[var(--cv-fill)]"
        style={{
          clipPath: `polygon(0 0, 100% 0, 100% calc(100% - ${fold}px), calc(100% - ${fold}px) 100%, 0 100%)`,
        }}
      />
      <span
        aria-hidden="true"
        className="absolute bottom-0 right-0 bg-[color-mix(in_oklab,var(--cv-fill)_72%,var(--vis-color-fg))]"
        style={{ width: fold, height: fold, clipPath: 'polygon(0 0, 100% 0, 0 100%)' }}
      />
      <span className="relative block">
        {card.picture && <span className={`block ${NEAR}`}><ItemPicture picture={card.picture} /></span>}
        <span className={`block ${PAD[card.size]} pb-(--layout-lg) ${MOVES}`}>
          <span className={`block ${NEAR}`}>
            <Heading card={card} mark={mark} titleClass={`${TITLE_SIZE[card.size]} ${TITLE}`} />
            {card.text && <ItemText text={card.text} />}
          </span>
          {card.media && <ItemMedia media={card.media} />}
          <span className={`block ${NEAR}`}>
            <Badges badges={card.badges} />
            {card.progress !== undefined && <ItemProgress value={card.progress} className="mt-(--layout-sm) h-[3px]" />}
          </span>
        </span>
      </span>
      <FarTitle card={card} mark={mark} place={card.media ? 'items-start px-(--layout-md) pt-(--layout-sm)' : undefined} />
    </>
  );
}

/** A heading on the board: words with no border. */
function TextFace({ card }: { card: LiveCanvasCard }) {
  return (
    <span className={`block ${MOVES}`}>
      <span className="flex min-w-0 items-center gap-(--layout-gap)">
        {card.icon && <AppIcon name={card.icon} className={`size-(--vis-icon-row) shrink-0 ${INK}`} />}
        <span
          className={`min-w-0 [overflow-wrap:anywhere] ${HEADING_SIZE[card.size]} ${card.color ? INK : TITLE}`}
        >
          {card.title}
        </span>
        {card.meta && <ItemMeta meta={card.meta} className={`ml-auto text-right ${NEAR}`} />}
      </span>
      {card.text && <ItemText text={card.text} className={`${HINT} ${NEAR}`} />}
      {card.picture && <span className={`block ${NEAR}`}><ItemPicture picture={card.picture} isLoose /></span>}
      {card.media && <ItemMedia media={card.media} />}
      {(card.badges.length > 0 || card.progress !== undefined) && (
        <span className={`block ${NEAR}`}>
          <Badges badges={card.badges} />
          {card.progress !== undefined && <ItemProgress value={card.progress} className="mt-(--layout-sm) h-[3px]" />}
        </span>
      )}
    </span>
  );
}

/** The title in the middle of an outline. The outline itself is `ShapeOutline`. */
function ShapeFace({ card, mark }: { card: LiveCanvasCard; mark: CanvasToneMark }) {
  return (
    <span className={`relative flex min-w-0 max-w-full flex-col items-center text-center ${MOVES}`}>
      <span className={`flex min-w-0 max-w-full items-center gap-(--layout-compact) ${NEAR}`}>
        {card.icon && <AppIcon name={card.icon} className={`size-(--vis-icon-row) shrink-0 ${INK}`} />}
        {card.tone && mark(card.tone)}
        <span className={`min-w-0 emphasis-heading [overflow-wrap:anywhere] ${TITLE_SIZE[card.size]} ${TITLE}`}>
          {card.title}
        </span>
      </span>
      {card.text && <ItemText text={card.text} className={`${TEXT} max-w-full [&_p]:text-center ${NEAR}`} />}
      {card.picture && <span className={`max-w-full ${NEAR}`}><ItemPicture picture={card.picture} isLoose /></span>}
      {card.meta && <ItemMeta meta={card.meta} className={`max-w-full ${NEAR}`} />}
      {card.media && <ItemMedia media={card.media} />}
      {(card.badges.length > 0 || card.progress !== undefined) && (
        <span className={`flex max-w-full flex-col items-center ${NEAR}`}>
          <Badges badges={card.badges} />
          {card.progress !== undefined && <ItemProgress value={card.progress} className="mt-(--layout-compact) h-[3px] w-14 max-w-full" />}
        </span>
      )}
    </span>
  );
}

/**
 * The outline of a shape, drawn half a pixel inside its box: the outer edge of the
 * line stands on the box, as a CSS border does, so an arrow ends on it.
 */
function ShapeOutline({ card, box, isSelected }: { card: LiveCanvasCard; box: CanvasBox; isSelected: boolean }) {
  const { width, dash, isRound } = OUTLINE[card.border];
  const inset = Math.max(1, width) / 2;
  const w = Math.max(1, box.width - 2 * inset);
  const h = Math.max(1, box.height - 2 * inset);
  const outline = canvasShapePath(card.shape, w, h);
  const detail = canvasShapeDetail(card.shape, w, h);
  const line = {
    strokeWidth: width,
    strokeDasharray: dash,
    strokeLinecap: isRound ? ('round' as const) : undefined,
    strokeLinejoin: 'round' as const,
  };
  return (
    <svg
      aria-hidden="true"
      className="pointer-events-none absolute left-0 top-0 overflow-visible"
      width={box.width}
      height={box.height}
    >
      <g transform={`translate(${inset} ${inset})`}>
        <path
          d={outline}
          className={`fill-[var(--cv-fill)] ${width ? 'stroke-[var(--cv-edge)]' : ''}`}
          {...line}
        />
        {card.border === 'double' && (
          <path
            d={outline}
            className={`fill-none ${card.fill === 'none' ? 'stroke-ink' : 'stroke-[var(--cv-fill)]'}`}
            strokeWidth={1}
          />
        )}
        {detail && width > 0 && <path d={detail} className="fill-none stroke-[var(--cv-edge)]" {...line} />}
        {/* The press area has the form of the shape, and that clip cuts its focus outline. */}
        <path
          d={outline}
          className="hidden fill-none stroke-accent/60 group-has-[[data-canvas-select]:focus-visible]/item:block"
          strokeWidth={5}
          strokeLinejoin="round"
        />
        {isSelected && (
          <path d={outline} className="fill-none stroke-accent" strokeWidth={2} strokeLinejoin="round" />
        )}
      </g>
    </svg>
  );
}

/** A motion of the whole item. It changes no edge, so each arrow stays on the item. */
const MOTION = {
  pulse: 'animate-canvas-pulse',
  glow: 'animate-canvas-glow',
} as const;

/**
 * One item at its box. `data-canvas-card` is the body that the layout measures. A
 * frame is as large as its box, and the layout measures its header.
 */
function ItemFace({ card, mark }: { card: LiveCanvasCard; mark: CanvasToneMark }) {
  switch (card.kind) {
    case 'card': return <CardFace card={card} mark={mark} />;
    case 'note': return <NoteFace card={card} mark={mark} />;
    case 'shape': return <ShapeFace card={card} mark={mark} />;
    case 'text': return <TextFace card={card} />;
    case 'frame': return <FrameFace card={card} mark={mark} />;
  }
}

function FrameFace({ card, mark }: { card: LiveCanvasCard; mark: CanvasToneMark }) {
  return (
    <div data-canvas-head="" className="relative px-(--layout-md) pb-(--layout-sm) pt-(--layout-control)">
      <span className={`block ${NEAR} ${MOVES}`}>
        <Heading card={card} mark={mark} titleClass={`${TITLE_SIZE[card.size]} ${TITLE}`} />
      </span>
      <FarTitle card={card} mark={mark} place={card.media ? 'items-start px-(--layout-md) pt-(--layout-control)' : undefined} />
      {card.text && <ItemText text={card.text} className={`${HINT} ${NEAR}`} />}
      {(card.picture || card.media) && (
        <span className="block max-w-80">
          {card.picture && <span className={`block ${NEAR}`}><ItemPicture picture={card.picture} isLoose /></span>}
          {card.media && <ItemMedia media={card.media} />}
        </span>
      )}
      {(card.badges.length > 0 || card.progress !== undefined) && (
        <span className={`block ${NEAR} ${MOVES}`}>
          <Badges badges={card.badges} />
          {card.progress !== undefined && <ItemProgress value={card.progress} className="mt-(--layout-sm) h-[3px]" />}
        </span>
      )}
    </div>
  );
}

function itemStyle(card: LiveCanvasCard, box: CanvasBox, isSelected: boolean) {
  const { kind } = card;
  const isFrame = kind === 'frame';
  const isShape = kind === 'shape';
  const isBoxed = kind === 'card' || isFrame;
  const room = SHAPE_ROOM[card.shape];
  const style: CSSProperties = isFrame
    ? { height: box.height }
    : isShape
      ? {
          minHeight: canvasItemMinHeight(card),
          paddingInline: Math.round(box.width * room.x),
          gridTemplateRows: `minmax(8px, ${room.top}fr) minmax(min-content, 1fr) minmax(8px, ${room.bottom}fr)`,
        }
      : { minHeight: canvasItemMinHeight(card) };
  const ring =
    isSelected && !isShape ? 'outline outline-2 outline-offset-2 outline-accent' : '';
  const whole = card.animation === 'pulse' || card.animation === 'glow' ? card.animation : undefined;
  const motionName = whole === 'glow' && !isBoxed ? 'animate-canvas-glow-form' : whole && MOTION[whole];
  const motion = motionName ? `${motionName} motion-reduce:animate-none` : '';
  return { kind, isShape, isBoxed, style, ring, whole, motion };
}

function Item({
  card,
  box,
  mark,
  after,
  isSelected,
  onSelect,
  talkCount,
  talkState,
  isTalkOpen,
  onTalk,
}: {
  card: LiveCanvasCard;
  box: CanvasBox;
  mark: CanvasToneMark;
  /** The titles of the items that the arrows of this item come from, as one line. */
  after: string;
  isSelected: boolean;
  /** Absent on a board where a person selects nothing. */
  onSelect?: (itemId: string) => void;
  /** How many messages and saved drafts the threads of the item hold. */
  talkCount: number;
  /** Absent for an item with no thread. */
  talkState?: CanvasTalkState;
  isTalkOpen: boolean;
  /** Opens the discussion of the item. Absent when there is nothing to show or to write. */
  onTalk?: (itemId: string) => void;
}) {
  const { kind, isShape, isBoxed, style, ring, whole, motion } = itemStyle(card, box, isSelected);
  return (
    <div
      className="absolute"
      style={{ left: box.x, top: box.y, width: box.width, zIndex: box.depth }}
    >
      <div
        data-canvas-card={card.id}
        data-canvas-kind={kind}
        // A sticky note with no colour is yellow, as a paper one is.
        data-canvas-color={card.color ?? (kind === 'note' ? 'yellow' : undefined)}
        data-canvas-tone={card.tone}
        data-motion={whole ? undefined : card.animation}
        data-canvas-fill={card.fill}
        data-canvas-border={isBoxed ? card.border : undefined}
        className={`group/item relative text-left ${motion} ${ring} ${
          isBoxed ? 'border border-[var(--cv-edge)] bg-[var(--cv-fill)]' : ''
        } ${isShape ? 'grid' : ''}`}
        style={style}
      >
        {isShape && <ShapeOutline card={card} box={box} isSelected={isSelected} />}
        <CanvasSelection {...{ onSelect, card, isSelected, isShape, box, mark }} />
        {/* The camera sets the scale variables on the frame. The words do not use them,
            so they drop them here and a zoom does not style the words again. A value
            that the frame can also have, such as 1, does not stop that. */}
        <div className={`pointer-events-none [--cv-mark:initial] [--cv-weight:initial] ${isShape ? 'relative row-start-2 min-w-0 max-w-full self-center' : ''}`}>
          <ItemFace card={card} mark={mark} />
          {after && <span className="sr-only">After {after}</span>}
        </div>
        {onTalk && (
          <TalkMark
            title={card.title}
            count={talkCount}
            state={talkState}
            isOpen={isTalkOpen}
            onOpen={() => onTalk(card.id)}
            corner={isShape ? cornerOf(card, box) : undefined}
          />
        )}
      </div>
      {card.caption && (
        <div
          data-canvas-caption=""
          className={`pt-(--layout-compact) text-center type-media-caption text-dialog-hint [overflow-wrap:anywhere] ${NEAR}`}
        >
          {card.caption}
        </div>
      )}
    </div>
  );
}

/**
 * A pan, a zoom and a patch of another item draw this item again only when its own
 * card, its box or its state changed. The layout makes each box again, so the boxes
 * compare by their numbers.
 */
export const CanvasItem = memo(Item, (held, next) => {
  const a = held.box;
  const b = next.box;
  return (
    held.card === next.card &&
    a.x === b.x &&
    a.y === b.y &&
    a.width === b.width &&
    a.height === b.height &&
    a.depth === b.depth &&
    held.mark === next.mark &&
    held.after === next.after &&
    held.isSelected === next.isSelected &&
    held.onSelect === next.onSelect &&
    held.talkCount === next.talkCount &&
    held.talkState === next.talkState &&
    held.isTalkOpen === next.isTalkOpen &&
    held.onTalk === next.onTalk
  );
});

function CanvasSelection({ onSelect, card, isSelected, isShape, box, mark }: {
  onSelect: ((itemId: string) => void) | undefined;
  card: LiveCanvasCard;
  isSelected: boolean;
  isShape: boolean;
  box: CanvasBox;
  mark: CanvasToneMark;
}) {
  return (
    <>
      {onSelect && (
        <Button
          type="button"
          data-canvas-select={card.id}
          aria-pressed={isSelected}
          aria-label={card.title}
          variant="plain"
          nativeClick
          className={CANVAS_SELECT_CLASS}
          style={
            isShape ? { clipPath: `path('${canvasShapePath(card.shape, box.width, box.height)}')` } : undefined
          }
          onClick={() => onSelect(card.id)}
        />
      )}
      {isShape && (
        <FarTitle
          card={card}
          mark={mark}
          place="pointer-events-none justify-center px-(--layout-sm)"
        />
      )}
    </>
  );
}
