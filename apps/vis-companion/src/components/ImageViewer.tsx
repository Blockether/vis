import {
  useCallback,
  useContext,
  useEffect,
  useLayoutEffect,
  useMemo,
  useRef,
  useState,
  type ReactNode,
} from 'react';
import { createPortal } from 'react-dom';
import { overlayLayer, sessionLayer } from '@/components/ui/layers';
import { AttachImageContext } from '../lib/attach-image';
import { PEN_COLORS, flattenAnnotations, type Tool } from '../lib/annotate';
import { copyImage } from '../lib/image-share';
import { editedFilename } from '../lib/image-file';
import { isAppForeground, isKeyboardInputElement } from '../lib/viewport';
import { MAX_SCALE, MIN_SCALE, partPixels, type Rect } from '../lib/zoom-pan';
import { useZoomPan, ZOOM_FRAME_CLASS, ZOOMED_CLASS } from '../lib/zoom-surface';
import {
  AnnotationLayer,
  ColorPicker,
  HistoryButtons,
  ToolPicker,
  EditorSlider,
  WidthSlider,
  type AnnotationSurface,
} from './AnnotationLayer';
import {
  CheckIcon,
  ChevronIcon,
  CloseIcon,
  CopyIcon,
  MinusIcon,
  PlusIcon,
  TrimIcon,
} from './icons';
import { useFileActions } from './Media';
import { Button } from '@/components/ui/button';
import { CropFrame } from './CropFrame';
import { Spinner } from '@/components/ui/spinner';
import { cn } from '@/lib/utils';
import { useGalleryStep, type GalleryPicture } from '../lib/gallery';
import { useStickyOverlay } from '../lib/sticky-overlay';

interface ExpandableImageProps {
  src: string;
  alt: string;
  className: string;
  children?: ReactNode;
  /** Extra classes for the zoom trigger itself, e.g. `shrink-0` inside a flex row. */
  frameClassName?: string;
  loading?: 'eager' | 'lazy';
  decoding?: 'async' | 'auto' | 'sync';
  onError?: () => void;
  /**
   * Given, the viewer can hand the picture BACK: the flattened image (original
   * pixels plus every annotation) for the caller to put where the original was.
   * That is what makes a not-yet-sent attachment editable rather than read-only.
   */
  onApply?: (edited: Blob) => void | Promise<void>;
  /** Stable identity when a download gives the same picture a new object URL. */
  overlayId?: string;
  /**
   * Where this picture sits in the gallery its call site laid out. Given, and
   * inside an {@link ImageGallery}, the viewer it opens can walk to its
   * neighbours; without one the picture is alone on screen.
   */
  galleryAt?: number;
}

interface ImageViewerProps {
  src: string;
  name: string;
  onClose: () => void;
  onApply?: (edited: Blob) => void | Promise<void>;
  /**
   * What the band's verb says when the picture can go back. "Save" replaces the
   * attachment it came from; a capture of a document has no slot yet, so it says
   * "Attach to message" instead — the promise made to the human has to match what
   * actually happens.
   */
  applyLabel?: string;
  /**
   * The gallery this picture belongs to, in reading order, and `at` is where
   * `src` sits in it. Given two or more, the viewer steps through them with the
   * arrow keys and its own two buttons, so a contact sheet is read in the
   * viewer instead of one close-and-tap per picture.
   */
  pictures?: GalleryPicture[];
  at?: number;
  /** Cover the session pane, or the app when opened over an app-wide sheet. */
  within?: 'app' | 'session';
}

export function ExpandableImage({
  src,
  alt,
  className,
  children,
  frameClassName = '',
  loading = 'lazy',
  decoding = 'async',
  onError,
  onApply,
  overlayId,
  galleryAt,
}: ExpandableImageProps) {
  // The picture is identified by its BYTES, not by this instance: when a turn
  // settles, the transcript re-mounts the row that owns this trigger, and a
  // reader looking at the picture must not be dropped back onto the answer.
  //
  // Memoized because `src` may BE the bytes: a composer attachment is a base64
  // data URL, so composing the key on every render allocated — and compared —
  // megabytes for every keystroke of the message being typed beside it.
  const overlayKey = useMemo(() => (overlayId ? `image:attachment:${overlayId}` : `image:${src}`), [overlayId, src]);
  const [open, setOpen] = useStickyOverlay(overlayKey);
  // A picture laid out in a grid is one step of that grid's gallery. An
  // EDITABLE one is not: `onApply` hands the flattened result back to the slot
  // THIS trigger owns, so a viewer that had walked to a neighbour would send
  // the wrong picture back to it.
  const step = useGalleryStep(onApply ? undefined : galleryAt, {
    src,
    name: alt,
  });
  const imageFrame = cn(children ? 'flex min-w-0 items-center gap-1.5' : 'block', frameClassName);

  return (
    <>
      <Button
        type="button"
        variant="plain"
        nativeClick
        // The image fills the control that opens it.
        className={cn('max-w-full appearance-none border-0 bg-transparent p-0 text-left', imageFrame)}
        onClick={() => setOpen(true)}
        aria-label={`Open ${alt} full screen`}
      >
        <img
          src={src}
          alt={alt}
          aria-hidden={children ? true : undefined}
          loading={loading}
          decoding={decoding}
          onError={onError}
          className={className}
        />
        {children}
      </Button>
      {open && (
        <ImageViewer
          src={src}
          name={alt}
          pictures={step?.pictures}
          at={step?.at}
          onApply={onApply}
          onClose={() => setOpen(false)}
        />
      )}
    </>
  );
}

/**
 * A picture, full screen: pinch/scroll/double-click zoom, pan, and a pen. Given
 * `onApply` it also hands the flattened result back, which is what makes an
 * attachment editable and a rendered document page sendable.
 *
 * The viewer itself owns only the SCREEN: what to announce, which button is busy.
 * The zoom, pan and swipe come from `lib/zoom-surface`, which a PDF page shares,
 * the strokes belong to {@link AnnotationLayer}, flattening to
 * `lib/annotate` and the platform sheets to `lib/image-share` — so each of
 * those can be used, and tested, without opening a full-screen dialog.
 */
export function ImageViewer({
  src,
  name,
  onClose,
  onApply,
  applyLabel = onApply ? 'Save' : 'Attach to message',
  pictures,
  at,
  within = 'session',
}: ImageViewerProps) {
  // Image taps can leave the composer focused. Dismiss its keyboard before paint.
  useLayoutEffect(() => {
    const active = document.activeElement;
    if (isAppForeground() && isKeyboardInputElement(active)) active.blur();
  }, []);

  const imageRef = useRef<HTMLImageElement | null>(null);
  const annotationRef = useRef<AnnotationSurface | null>(null);
  const [canUndo, setCanUndo] = useState(false);
  const [canRedo, setCanRedo] = useState(false);
  const [penColor, setPenColor] = useState<string>(PEN_COLORS[0].value);
  // The picture opens to look at: the hand moves it until a tool is chosen.
  const [crop, setCrop] = useState<Rect | null>(null);
  const [tool, setTool] = useState<Tool>('select');
  const [penSize, setPenSize] = useState(1);
  const [strokeCount, setStrokeCount] = useState(0);
  const [busy, setBusy] = useState<'copy' | 'apply' | 'trim' | null>(null);
  const [status, setStatus] = useState('');
  const [error, setError] = useState('');
  // A gallery of one is not a gallery: nothing to step to, so no stepper, no
  // arrow keys and no position to report.
  const gallery = pictures && pictures.length > 1 ? pictures : null;
  // Where the reader stands is remembered by the picture's BYTES, never by an
  // index: the gallery is discovered as its tiles land, so a neighbour that
  // arrives late renumbers the list under an open viewer. Holding the src keeps
  // the reader on the picture being read; holding a number would slide them off
  // it. Until this picture is registered the props are the whole gallery of one
  // the viewer can show.
  const [shownSrc, setShownSrc] = useState(src);
  // Keep the original picture and its marks until the viewer closes.
  const [trimmed, setTrimmed] = useState<{ src: string; name: string } | null>(null);
  const trimUrlsRef = useRef<string[]>([]);
  const dropTrim = useCallback(() => {
    for (const url of trimUrlsRef.current) URL.revokeObjectURL(url);
    trimUrlsRef.current = [];
    setTrimmed(null);
  }, []);
  // A trim lives in memory for as long as the viewer is open and not one
  // moment longer — a closed dialog that keeps its blobs is a leak per tap.
  useEffect(() => dropTrim, [dropTrim]);
  const found = gallery ? gallery.findIndex((picture) => picture.src === shownSrc) : -1;
  const step = found < 0 ? (at ?? 0) : found;
  const untrimmed = (found < 0 ? undefined : gallery?.[found]) ?? { src, name };
  const attach = useContext(AttachImageContext);
  const editable = onApply !== undefined || attach !== null;
  const compactFooter = !gallery && !trimmed;
  const drawing = editable && !crop && (tool !== 'select' || strokeCount > 0);
  const shown = trimmed ?? untrimmed;
  const hasEdits = strokeCount > 0 || trimmed !== null || crop !== null;

  /**
   * Walk to another picture of the same gallery.
   *
   * A step lands on a NEW picture, so it starts the way an opened one does:
   * fitted, unzoomed, and without the previous picture's strokes floating over
   * bytes they were never drawn on. An edit therefore holds the viewer still —
   * an arrow key mid-sketch would throw the sketch away.
   */
  const stepTo = useCallback(
    (next: number) => {
      if (!gallery || hasEdits) return;
      const target = Math.min(Math.max(next, 0), gallery.length - 1);
      if (target === step) return;
      annotationRef.current?.clear();
      dropTrim();
      setStatus('');
      setError('');
      setShownSrc(gallery[target].src);
    },
    [gallery, hasEdits, step, dropTrim],
  );

  // The zoom, the pan and the swipe are the ones a PDF page takes too
  // (`lib/zoom-surface`). A new picture opens fitted.
  const [scale, setScale] = useState(1);
  const { viewportRef, transformedRef, handlers, labelRef, reset, zoomBy, transformRef } = useZoomPan({
    resetKey: shown.src,
    locked: crop !== null,
    selecting: tool === 'select',
    onChange: (transform) => setScale(transform.scale),
    pen: drawing ? annotationRef : null,
    swipe: gallery
      ? {
          back: step > 0,
          forward: step < gallery.length - 1,
          onStep: (direction) => stepTo(step + direction),
        }
      : null,
  });

  useEffect(() => {
    const previousOverflow = document.body.style.overflow;
    document.body.style.overflow = 'hidden';
    // Left and right are what a reader already presses in front of a gallery,
    // on a phone keyboard as much as on a desktop one, so the viewer answers
    // them instead of making the reader close it once per picture.
    const keyDown = (event: KeyboardEvent) => {
      // Text typed on the picture keeps its own keys: Escape, arrows, undo.
      if (event.target instanceof Element && isKeyboardInputElement(event.target)) return;
      if (crop) {
        if (event.key === 'Escape') setCrop(null);
        return;
      }
      if (editable && !event.altKey && !event.isComposing && (event.metaKey || event.ctrlKey)) {
        const key = event.key.toLowerCase();
        if (key === 'z' || (event.ctrlKey && !event.shiftKey && key === 'y')) {
          event.preventDefault();
          event.stopPropagation();
          if (event.shiftKey || key === 'y') annotationRef.current?.redo();
          else annotationRef.current?.undo();
          return;
        }
      }
      if (event.key === 'Escape') {
        if (document.querySelector('[aria-label="Shapes"]')) return;
        event.preventDefault();
        onClose();
      }
      // The width slider owns its own arrows.
      if (event.target instanceof Element && event.target.closest('[role="slider"]')) return;
      if (event.key === 'ArrowLeft') stepTo(step - 1);
      if (event.key === 'ArrowRight') stepTo(step + 1);
    };
    window.addEventListener('keydown', keyDown, true);
    return () => {
      document.body.style.overflow = previousOverflow;
      window.removeEventListener('keydown', keyDown, true);
    };
  }, [crop, editable, onClose, stepTo, step]);

  function fitAnnotations() {
    const image = imageRef.current;
    if (image) annotationRef.current?.fit(image.naturalWidth, image.naturalHeight);
  }

  async function applyCrop() {
    const image = imageRef.current;
    const part = crop;
    if (!image || !part) return;
    setBusy('trim');
    setError('');
    setStatus('Trimming…');
    try {
      const blob = await flattenAnnotations(image, null, part);
      const url = URL.createObjectURL(blob);
      trimUrlsRef.current.push(url);
      const size = partPixels(part, image.naturalWidth, image.naturalHeight);
      const layer = annotationRef.current;
      if (layer) layer.crop(
        part.x * image.naturalWidth, part.y * image.naturalHeight, size.width, size.height,
      );
      reset();
      setCrop(null);
      setTrimmed({ src: url, name: shown.name });
      setStatus(`Trimmed to ${size.width} × ${size.height}.`);
    } catch (cause) {
      setStatus('');
      setError(cause instanceof Error ? cause.message : 'Could not trim this image');
    }
    setBusy(null);
  }

  function editedImage(): Promise<Blob> {
    const image = imageRef.current;
    if (!image) throw new Error('Image is not ready');
    return flattenAnnotations(image, annotationRef.current?.canvas() ?? null);
  }

  // The picture leaves as the viewer shows it: trimmed and drawn on, as a PNG.
  const file = useFileActions({
    name: editedFilename(shown.name),
    mediaType: 'image/png',
    noun: 'Image',
    load: async () => editedImage(),
  });

  /** Announce completed work without leaving a visible line below the toolbar. */
  async function run(
    kind: 'copy' | 'apply',
    fallback: string,
    work: (blob: Blob) => Promise<string>,
  ) {
    setBusy(kind);
    setStatus('');
    setError('');
    try {
      setStatus(await work(await editedImage()));
    } catch (cause) {
      setError(cause instanceof Error ? cause.message : fallback);
    }
    setBusy(null);
  }

  /**
   * Hand the edited picture back to whoever opened the viewer, and leave. The
   * caller owns the slot it came from, so an annotated attachment REPLACES itself
   * instead of arriving as a second copy, and the original bytes are never mutated
   * here. The footer check calls this from the pencil's own slot: accepting a drawing
   * changes the tool in place instead of adding a detached verb to the title band.
   */
  async function applyEdit() {
    if (!editable) return;
    // Save on an untouched pending attachment means "keep this one and leave".
    // Re-encoding a phone photo to a full-resolution PNG did no work for the
    // human and could pin WebKit's main thread long enough to lock the app.
    if (onApply && !hasEdits) {
      onClose();
      return;
    }
    await run('apply', 'Could not save this edit', async (blob) => {
      if (onApply) await onApply(blob);
      else if (attach) await attach(blob, editedFilename(shown.name));
      onClose();
      return '';
    });
  }

  const applyName =
    applyLabel === 'Save' ? (busy === 'apply' ? 'Saving changes' : 'Save changes') : applyLabel;

  /** The zoom slider is logarithmic: each step reads as the same change. */
  const zoomShare = Math.log(scale / MIN_SCALE) / Math.log(MAX_SCALE / MIN_SCALE);
  const zoomTo = (share: number) => {
    const next = MIN_SCALE * (MAX_SCALE / MIN_SCALE) ** share;
    zoomBy(next / transformRef.current.scale);
  };

  const { host, position } = within === 'session' ? sessionLayer() : overlayLayer();
  const viewer = (
    <div
      // The editor covers the session pane, not the window: the session list
      // stays in reach. The pane is the size container, so the picture's cap
      // reads the pane's size, not the screen's.
      className={`${position} inset-0 z-[100] isolate bg-panel text-white [container-type:size] [--card-h:100cqh] [--card-w:100cqw]`}
      role="dialog"
      aria-modal="true"
      aria-label={`${shown.name} image viewer`}
    >
      {/* THE VIEWER IS THE EDITOR. One card, no mode to enter: the way out and the
          name top left, the tools in one strip top centre (Move is chosen, so the
          picture pans until a pen is picked), file verbs, undo and redo top right, the nib on
          the left edge, the inks along the bottom and the check that keeps the
          edit bottom right. Every corner is square, like the rest of the app. */}
      <div className="absolute inset-0 overflow-hidden bg-panel">
        <div className="sr-only" aria-live="polite">
          {status || (gallery ? `${step + 1} of ${gallery.length}` : '')}
        </div>
        {error && (
          <div
            role="alert"
            className="absolute inset-x-4 top-[calc(4rem+env(safe-area-inset-top))] z-30 mx-auto max-w-lg border border-dialog-edge bg-warn-surface px-3 py-2 text-center font-mono text-chip text-answer-foreground shadow-float"
          >
            {error}
          </div>
        )}

        {/* THE PICTURE CLEARS THE CHROME THAT CLEARS THE NOTCH.

            The bars float over the picture, so the frame's pads keep it off them,
            and under a notch the top bar is the safe-area inset taller. The
            picture's cap is the screen less those pads (`--chrome` tall, `--side`
            wide): a percentage does not work here, because the box around the
            picture has no height of its own, and a tall picture then runs under
            the bars at 100%. On a phone the inks take their own row.

            HANDWRITING IS NOT A SELECTION.

            Reported from an iPad: circles drew fine, but writing letters selected
            the picture instead of marking it. Letters are many short, quick
            strokes in one small patch — what WebKit's touch recogniser reads as
            the tap-drag that SELECTS, which neither `touch-action` nor a cancelled
            `pointerdown` speaks to. A stroke may start on the margin, so the
            viewport declares itself unselectable too, not only the sheet over the
            picture. */}
        <div
          data-slot="viewer-stage"
          className={cn(
            // THE WORK AREA HAS AN EDGE. The picture pans, zooms and takes ink
            // inside this box only; the bars and sliders sit outside it. The box
            // is a sunken well, a step darker than the chrome in either theme.
            'absolute inset-x-0 top-[calc(var(--bar)+env(safe-area-inset-top))] bottom-[calc(var(--footer)+env(safe-area-inset-bottom))] [--side:0.625rem] [--chrome:calc(var(--bar)+var(--footer)+0.625rem)] @xl:[--chrome:9rem] @xl:[--side:11.5rem] grid cursor-grab place-items-center border border-edge-strong bg-[color-mix(in_oklab,var(--fg)_9%,var(--surface))] p-1 @xl:p-3 shadow-[inset_0_1px_6px_color-mix(in_oklab,var(--fg)_12%,transparent)] active:cursor-grabbing @xl:inset-x-20 @xl:top-14 @xl:bottom-16',
            editable && !crop ? '[--bar:6rem]' : '[--bar:3.5rem]',
            crop ? '[--footer:1rem]' : editable && !compactFooter ? '[--footer:7rem]' : '[--footer:5rem]',
            ZOOM_FRAME_CLASS,
          )}
          {...(crop ? {} : handlers)}
          ref={viewportRef}
        >
          <div ref={transformedRef} className={`relative inline-block ${ZOOMED_CLASS}`}>
            <img
              ref={imageRef}
              src={shown.src}
              alt={shown.name}
              draggable={false}
              onLoad={fitAnnotations}
              className="block max-h-[calc(var(--card-h)-var(--chrome)-env(safe-area-inset-top)-env(safe-area-inset-bottom))] max-w-[calc(var(--card-w)-var(--side))] select-none object-contain @xl:max-h-[calc(var(--card-h)-var(--chrome))]"
            />
            {editable ? (
              <AnnotationLayer
                ref={annotationRef}
                active={drawing}
                color={penColor}
                tool={tool}
                size={penSize}
                onStrokesChange={setStrokeCount}
                onUndoChange={setCanUndo}
                onRedoChange={setCanRedo}
                label="Image annotation layer"
                className="absolute inset-0 size-full"
              />
            ) : null}
            {crop && <CropFrame area={crop} onChange={setCrop} />}
          </div>
        </div>

        {crop ? (
          <div className="absolute inset-x-0 top-[env(safe-area-inset-top)] flex h-14 items-center justify-between px-4">
            <Button size="icon" variant="ghost" aria-label="Cancel crop" title="Cancel crop" disabled={busy !== null} onClick={() => setCrop(null)}>
              <CloseIcon className="size-4" />
            </Button>
            <Button size="icon" variant="default" aria-label="Apply crop" title="Apply crop" disabled={busy !== null} onClick={() => void applyCrop()}>
              {busy === 'trim' ? <Spinner /> : <CheckIcon className="size-5" />}
            </Button>
          </div>
        ) : (
        <>
        <div
          data-slot="viewer-bar"
          className="pointer-events-none absolute inset-x-0 top-0 z-20 flex h-[calc(3.5rem+env(safe-area-inset-top))] items-center gap-2 px-3 pt-[env(safe-area-inset-top)] @xl:h-14 @xl:px-4 @xl:pt-0 [&>*]:pointer-events-auto"
        >
          <Button
            type="button"
            size="icon"
            variant="ghost"
            aria-label={`Close ${shown.name}`}
            title="Close"
            onClick={onClose}
          >
            <CloseIcon className="size-4" />
          </Button>
          <div className="flex min-w-0 max-w-[min(30%,calc(50%-10rem))] items-baseline gap-2 font-mono text-meta text-dialog-hint @max-xl:sr-only">
            <h2 className="truncate font-normal" title={shown.name}>
              {shown.name}
            </h2>
            {gallery ? <span className="shrink-0 tabular-nums">{`${step + 1} of ${gallery.length}`}</span> : null}
          </div>
          {editable ? (
            <div className="absolute left-1/2 top-full flex h-10 items-center gap-5 mouse:gap-4 -translate-x-1/2 @xl:top-auto">
              <ToolPicker tool={tool} onTool={setTool} />
              <Button type="button" size="icon" variant="ghost" aria-label="Crop" title="Crop" disabled={busy !== null}
                onClick={() => {
                  reset();
                  setTool('select');
                  setError('');
                  setCrop({ x: 0.1, y: 0.1, width: 0.8, height: 0.8 });
                }}>
                <TrimIcon className="size-4" />
              </Button>
            </div>
          ) : null}
          <div className="ml-auto flex items-center gap-5 mouse:gap-4">
            {/* Copy and the file verbs share one row and one rhythm: the file cells are
                band buttons, so their band box and padding are taken off here. */}
            <div
              data-slot="viewer-file-actions"
              className="flex shrink-0 items-center gap-5 mouse:gap-4 [&>button]:w-auto [&>button]:self-center [&>button]:px-0"
            >
              <Button
                type="button"
                size="icon"
                variant="ghost"
                aria-label="Copy image"
                title="Copy image"
                onClick={() => run('copy', 'Could not copy image', (blob) => copyImage(blob, shown.name))}
                disabled={busy !== null}
              >
                <CopyIcon />
              </Button>
              {file.cells}
            </div>
            {editable ? (
              <HistoryButtons
                canUndo={canUndo}
                canRedo={canRedo}
                onUndo={() => annotationRef.current?.undo()}
                onRedo={() => annotationRef.current?.redo()}
              />
            ) : null}
          </div>
        </div>
        <div className="pointer-events-none absolute inset-x-0 top-[calc(3.5rem+env(safe-area-inset-top))] z-20 @xl:top-14">
          {file.notice}
        </div>

        {editable ? (
          <div className="absolute right-[52%] bottom-[env(safe-area-inset-bottom)] left-4 z-20 @xl:bottom-auto @xl:right-auto @xl:left-4 @xl:top-1/2 @xl:-translate-y-1/2">
            <WidthSlider size={penSize} onSize={setPenSize} />
          </div>
        ) : null}

        <div className={cn('absolute right-4 bottom-[env(safe-area-inset-bottom)] z-20 @xl:left-auto @xl:top-1/2 @xl:bottom-auto @xl:-translate-y-1/2', editable ? 'left-[52%]' : 'left-4')} role="group" aria-label="Zoom controls">
          <EditorSlider
            label="Zoom"
            share={zoomShare}
            onShare={zoomTo}
            valueText={`${Math.round(scale * 100)}%`}
            top={
              <Button type="button" size="icon" variant="ghost" onClick={() => zoomBy(1.35)} aria-label="Zoom in" title="Zoom in">
                <PlusIcon className="size-3" />
              </Button>
            }
            bottom={
              <Button type="button" size="icon" variant="ghost" onClick={() => zoomBy(1 / 1.35)} aria-label="Zoom out" title="Zoom out">
                <MinusIcon className="size-3" />
              </Button>
            }
            value={
              <Button
                type="button"
                variant="plain"
                nativeClick
                className="font-mono text-meta tabular-nums text-dialog-hint hover:text-white focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60"
                onClick={reset}
                aria-label="Reset zoom"
                title="Fit"
              >
                <span ref={labelRef}>{Math.round(scale * 100)}%</span>
              </Button>
            }
          />
        </div>

        <div className={cn('absolute inset-x-0 bottom-[calc(2.5rem+env(safe-area-inset-bottom))] z-20 flex gap-1 px-3 @xl:bottom-0 @xl:flex-row @xl:items-center @xl:gap-3 @xl:px-4 @xl:pb-3', compactFooter ? 'items-center justify-between' : 'flex-col')}>
          {editable ? (
            <div className="flex min-w-0 justify-center @xl:order-2 @xl:flex-1">
              <ColorPicker color={penColor} onColor={setPenColor} />
            </div>
          ) : null}
          <div className="flex items-center justify-between gap-5 mouse:gap-4 @xl:contents">
            <div className="flex items-center gap-5 mouse:gap-4 @xl:order-1 @xl:flex-1">
              {gallery ? (
                <div className="flex items-center gap-5 mouse:gap-4" role="group" aria-label="Pictures">
                  <Button type="button" size="icon" variant="ghost" aria-label="Previous picture" title="Previous picture" onClick={() => stepTo(step - 1)} disabled={hasEdits || step === 0}>
                    <ChevronIcon back />
                  </Button>
                  <Button type="button" size="icon" variant="ghost" aria-label="Next picture" title="Next picture" onClick={() => stepTo(step + 1)} disabled={hasEdits || step === gallery.length - 1}>
                    <ChevronIcon />
                  </Button>
                </div>
              ) : null}
              {trimmed && (
                <Button
                  variant="outline"
                  onClick={() => {
                    annotationRef.current?.undoCrop();
                    dropTrim();
                    reset();
                    setStatus('');
                    setError('');
                  }}
                  disabled={busy !== null}
                  aria-label="Undo trim"
                >
                  Undo trim
                </Button>
              )}
            </div>
            <div className="flex shrink-0 items-center justify-end gap-5 mouse:gap-4 @xl:order-3 @xl:flex-1">
            {editable ? (
              <Button
                type="button"
                size="icon"
                variant="default"
                aria-label={applyName}
                title={applyName}
                onClick={() => void applyEdit()}
                disabled={busy !== null}
              >
                {busy === 'apply' ? <Spinner /> : <CheckIcon className="size-5" />}
              </Button>
            ) : null}
            </div>
          </div>
        </div>
        </>
        )}
      </div>
    </div>
  );

  return createPortal(viewer, host);
}
