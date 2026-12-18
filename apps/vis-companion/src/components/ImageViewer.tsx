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
import { AttachImageContext } from '../lib/attach-image';
import { PEN_COLORS, flattenAnnotations, type Tool } from '../lib/annotate';
import { copyImage } from '../lib/image-share';
import { editedFilename } from '../lib/image-file';
import { isAppForeground, isKeyboardInputElement } from '../lib/viewport';
import { partPixels, visiblePart } from '../lib/zoom-pan';
import { useZoomPan, ZOOM_FRAME_CLASS, ZOOMED_CLASS } from '../lib/zoom-surface';
import {
  AnnotationLayer,
  ColorPicker,
  HistoryButtons,
  ToolPicker,
  WidthSlider,
  type AnnotationSurface,
} from './AnnotationLayer';
import {
  CheckIcon,
  ChevronIcon,
  CloseIcon,
  CopyIcon,
  DrawIcon,
  MinusIcon,
  PlusIcon,
  TrimIcon,
} from './icons';
import { useFileActions } from './Media';
import { Button } from '@/components/ui/button';
import { DialogHeader } from '@/components/ui/dialog';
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
}: ImageViewerProps) {
  // Image taps can leave the composer focused. Dismiss its keyboard before paint.
  useLayoutEffect(() => {
    const active = document.activeElement;
    if (isAppForeground() && isKeyboardInputElement(active)) active.blur();
  }, []);

  const imageRef = useRef<HTMLImageElement | null>(null);
  const annotationRef = useRef<AnnotationSurface | null>(null);
  const [drawingRequested, setDrawing] = useState(false);
  const [canUndo, setCanUndo] = useState(false);
  const [canRedo, setCanRedo] = useState(false);
  const [penColor, setPenColor] = useState<string>(PEN_COLORS[0].value);
  const [tool, setTool] = useState<Tool>('pen');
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
  // A trim REPLACES the picture on screen with the part of it that was in
  // view: everything after it — the pen, copy, share, apply — belongs to
  // those pixels. The original is never touched, so one tap gets it back.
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
  const drawing = editable && drawingRequested;
  const shown = trimmed ?? untrimmed;
  const hasEdits = strokeCount > 0 || trimmed !== null;

  /**
   * Walk to another picture of the same gallery.
   *
   * A step lands on a NEW picture, so it starts the way an opened one does:
   * fitted, unzoomed, and without the previous picture's strokes floating over
   * bytes they were never drawn on. Drawing therefore holds the viewer still —
   * an arrow key mid-sketch would throw the sketch away.
   */
  const stepTo = useCallback(
    (next: number) => {
      if (!gallery || drawing) return;
      const target = Math.min(Math.max(next, 0), gallery.length - 1);
      if (target === step) return;
      annotationRef.current?.clear();
      dropTrim();
      setStatus('');
      setError('');
      setShownSrc(gallery[target].src);
    },
    [gallery, drawing, step, dropTrim],
  );

  /** The editor's X: drop what was drawn and go back to the picture. */
  const leaveEditor = useCallback(() => {
    annotationRef.current?.clear();
    setDrawing(false);
  }, []);

  // The zoom, the pan and the swipe are the ones a PDF page takes too
  // (`lib/zoom-surface`). A new picture opens fitted.
  const { viewportRef, transformedRef, handlers, labelRef, reset, zoomBy } = useZoomPan({
    resetKey: shown.src,
    pen: drawing && tool !== 'select' ? annotationRef : null,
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
      if (drawing && !event.altKey && !event.isComposing && (event.metaKey || event.ctrlKey)) {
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
        event.preventDefault();
        if (drawing) leaveEditor();
        else onClose();
      }
      if (event.key === 'ArrowLeft') stepTo(step - 1);
      if (event.key === 'ArrowRight') stepTo(step + 1);
    };
    window.addEventListener('keydown', keyDown, true);
    return () => {
      document.body.style.overflow = previousOverflow;
      window.removeEventListener('keydown', keyDown, true);
    };
  }, [drawing, onClose, stepTo, step, leaveEditor]);

  function fitAnnotations() {
    const image = imageRef.current;
    if (image) annotationRef.current?.fit(image.naturalWidth, image.naturalHeight);
  }

  /**
   * Trim the picture to what the frame is SHOWING.
   *
   * Zoom and pan already choose a region; this makes that region the picture,
   * so a detail can be drawn on, copied, shared or sent without the page
   * around it. The crop is taken at the ORIGINAL resolution — the screen only
   * says WHICH pixels, never how many — and any strokes already on the layer
   * are flattened into it, so a trim never throws a mark away.
   */
  async function trimToView() {
    const image = imageRef.current;
    const frame = viewportRef.current;
    if (!image || !frame) return;
    const part = visiblePart(image.getBoundingClientRect(), frame.getBoundingClientRect());
    if (!part) {
      setStatus('');
      setError('Zoom in first — the whole picture is already in view.');
      return;
    }
    setBusy('trim');
    setError('');
    setStatus('Trimming…');
    try {
      const annotation = annotationRef.current;
      let canvas: HTMLCanvasElement | null = null;
      if (annotation) canvas = annotation.canvas();
      const blob = await flattenAnnotations(image, canvas, part);
      const url = URL.createObjectURL(blob);
      trimUrlsRef.current.push(url);
      const size = partPixels(part, image.naturalWidth, image.naturalHeight);
      // The strokes went INTO the trim; left on the layer they would be
      // painted a second time, stretched across the pixels that survived.
      const current = annotationRef.current;
      if (current) current.clear();
      reset();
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
    setDrawing(false);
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

  const viewer = (
    <div
      className={cn('fixed inset-0 z-[100] isolate text-white', drawing ? 'bg-ink/80' : 'bg-ink')}
      role="dialog"
      aria-modal="true"
      aria-label={`${shown.name} image viewer`}
    >
      {/* THE EDITOR IS ONE CARD. Drawing swaps the title band and the footer for
          the editor's own chrome: the way out top left, the tools in one pill top
          centre, undo and redo top right, the nib on the left edge, the inks along
          the bottom and the round check that keeps the edit bottom right. */}
      {drawing ? (
        <div
          aria-hidden="true"
          className="pointer-events-none absolute inset-0 bg-panel sm:inset-3 sm:rounded-[14px] sm:border sm:border-edge-strong sm:shadow-float"
        />
      ) : null}

      {drawing ? null : (
        <>
        {/* The picture's own title bar is the app's one dialog band. It floats over
            the image, clears the notch, and carries only the title and the way out.
            Drawing is accepted where it started: the pencil's footer slot changes to
            a check while the pen is active. */}
        <DialogHeader
          title={shown.name}
          subtitle={gallery ? `${step + 1} of ${gallery.length}` : undefined}
          isTitleTruncated
          // The arrows step the gallery the position counts, so they sit by it.
          actions={
            gallery ? (
              <div className="flex self-stretch" role="group" aria-label="Pictures">
                <Button
                  size="icon"
                  variant="band"
                  aria-label="Previous picture"
                  title="Previous picture"
                  onClick={() => stepTo(step - 1)}
                  disabled={drawing || step === 0}
                >
                  <ChevronIcon back />
                </Button>
                <Button
                  size="icon"
                  variant="band"
                  aria-label="Next picture"
                  title="Next picture"
                  onClick={() => stepTo(step + 1)}
                  disabled={drawing || step === gallery.length - 1}
                >
                  <ChevronIcon />
                </Button>
              </div>
            ) : undefined
          }
          isCloseLeading
          closeLabel={`Close ${shown.name}`}
          onClose={onClose}
          isUnderNotch
          isWindowTop
          // One surface with the footer: the band takes the panel, not the dark title ink.
          className="absolute inset-x-0 top-0 z-20 shadow-[inset_0_-1px_var(--color-edge-strong)] bg-panel text-white"
        />
        <div className="pointer-events-none absolute inset-x-0 top-[calc(3rem+env(safe-area-inset-top))] z-20 sm:top-12 mouse:top-9 titlebar:top-12">
          {file.notice}
        </div>


        </>
      )}

      <div className="sr-only" aria-live="polite">
        {status || (gallery ? `${step + 1} of ${gallery.length}` : '')}
      </div>
      {error && (
        <div
          role="alert"
          className="absolute inset-x-4 top-[calc(4rem+env(safe-area-inset-top))] z-20 mx-auto max-w-lg border border-dialog-edge bg-warn-surface px-3 py-2 text-center font-mono text-chip text-answer-foreground shadow-float"
        >
          {error}
        </div>
      )}

      {/* THE PICTURE CLEARS THE BAND THAT CLEARS THE NOTCH.

          The title bar floats over the image, so the top pad and the picture's
          own cap are what keep it off the glass — and under a notch that band
          is the safe-area inset TALLER (48px + inset). Both therefore carry the
          same inset the band does, and drop it again at `sm:` exactly where the
          band's `sm:pt-0` does, so picture and title never disagree about where
          the top of the screen is. The cap is the frame less its own pads
          (`--chrome` tall, `--side` wide): a percentage does not work here,
          because the box around the picture has no height of its own, and a
          tall picture then runs under the toolbar at 100%. The editor's chrome
          is taller and has the nib on the side, so it sets both wider.

          HANDWRITING IS NOT A SELECTION.

          Reported from an iPad: circles drew fine, but writing letters selected
          the picture instead of marking it. Letters are many short, quick
          strokes in one small patch — what WebKit's touch recogniser reads as
          the tap-drag that SELECTS, which neither `touch-action` nor a cancelled
          `pointerdown` speaks to. A stroke may start on the dark margin, so the
          viewport declares itself unselectable too, not only the sheet over the
          picture. */}
      <div
        className={cn(
          'absolute inset-0 grid cursor-grab place-items-center active:cursor-grabbing',
          drawing
            ? 'px-14 pb-[calc(4.5rem+env(safe-area-inset-bottom))] pt-[calc(4.5rem+env(safe-area-inset-top))] [--chrome:9rem] [--side:7rem] sm:px-16 sm:pb-20 sm:pt-20 sm:[--chrome:10rem] sm:[--side:8rem]'
            : 'px-4 pb-20 pt-[calc(4rem+env(safe-area-inset-top))] [--chrome:9rem] [--side:2rem] sm:pt-16',
          ZOOM_FRAME_CLASS,
        )}
        {...handlers}
        ref={viewportRef}
      >
        <div
          ref={transformedRef}
          className={`relative inline-block ${ZOOMED_CLASS}`}
        >
          <img
            ref={imageRef}
            src={shown.src}
            alt={shown.name}
            draggable={false}
            onLoad={fitAnnotations}
            className="block max-h-[calc(100dvh-var(--chrome)-env(safe-area-inset-top))] max-w-[calc(100vw-var(--side))] select-none object-contain sm:max-h-[calc(100dvh-var(--chrome))]"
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
        </div>
      </div>

      {drawing ? (
        <>
          <div className="pointer-events-none absolute inset-x-0 top-[calc(0.75rem+env(safe-area-inset-top))] z-20 flex items-center justify-between px-3 sm:top-6 sm:px-6 [&>*]:pointer-events-auto">
            <Button
              type="button"
              variant="plain"
              nativeClick
              className="grid size-8 place-items-center rounded-full text-white/70 hover:bg-white/10 hover:text-white focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-white/50"
              aria-label="Discard drawing"
              title="Discard drawing"
              onClick={leaveEditor}
            >
              <CloseIcon className="size-4" />
            </Button>
            <div className="absolute left-1/2 -translate-x-1/2">
              <ToolPicker tool={tool} onTool={setTool} />
            </div>
            <HistoryButtons
              canUndo={canUndo}
              canRedo={canRedo}
              onUndo={() => annotationRef.current?.undo()}
              onRedo={() => annotationRef.current?.redo()}
            />
          </div>

          <div className="absolute left-3 top-1/2 z-20 -translate-y-1/2 sm:left-7">
            <WidthSlider size={penSize} onSize={setPenSize} />
          </div>

          <div className="absolute inset-x-0 bottom-[calc(0.75rem+env(safe-area-inset-bottom))] z-20 flex items-center justify-center gap-3 pl-3 pr-14 sm:bottom-6 sm:px-20">
            <ColorPicker color={penColor} onColor={setPenColor} />
          </div>
          <Button
            type="button"
            variant="plain"
            nativeClick
            className="absolute bottom-[calc(0.75rem+env(safe-area-inset-bottom))] right-3 z-20 grid size-9 place-items-center rounded-full bg-white text-ink shadow-float hover:opacity-90 focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-link focus-visible:ring-offset-2 focus-visible:ring-offset-panel disabled:opacity-60 sm:bottom-6 sm:right-6"
            aria-label={applyName}
            title={applyName}
            onClick={() => void applyEdit()}
            disabled={busy !== null}
          >
            {busy === 'apply' ? <Spinner /> : <CheckIcon className="size-4" />}
          </Button>
        </>
      ) : (
        <div className="absolute inset-x-0 bottom-0 z-20 border-t border-edge-strong bg-panel pb-[max(0.75rem,env(safe-area-inset-bottom))] pl-[max(0.75rem,env(safe-area-inset-left))] pr-[max(0.75rem,env(safe-area-inset-right))] pt-2">
          <div className="mx-auto flex max-w-[1400px] items-center gap-5 overflow-x-auto overscroll-x-contain p-1.5 mouse:gap-2 mouse:p-0 mouse:pb-1">
            {/* One segmented control: the readout is the middle cell, not a field. */}
            <div
              className="flex shrink-0 items-stretch divide-x divide-field-edge border border-field-edge"
              role="group"
              aria-label="Zoom controls"
            >
              <Button
                size="icon"
                variant="outline"
                onClick={() => zoomBy(1 / 1.35)}
                aria-label="Zoom out"
                title="Zoom out"
              >
                <MinusIcon className="size-3" />
              </Button>
              <Button
                variant="outline"
                className="min-w-14 self-stretch border-0"
                onClick={reset}
                aria-label="Reset zoom"
              >
                <span ref={labelRef}>100%</span>
              </Button>
              <Button
                size="icon"
                variant="outline"
                onClick={() => zoomBy(1.35)}
                aria-label="Zoom in"
                title="Zoom in"
              >
                <PlusIcon className="size-3" />
              </Button>
            </div>

            {editable ? (
              <Button
                size="icon"
                variant={hasEdits ? 'default' : 'outline'}
                aria-label={hasEdits ? applyName : 'Draw on image'}
                title={hasEdits ? applyName : 'Draw on image'}
                onClick={() => {
                  if (hasEdits) {
                    void applyEdit();
                    return;
                  }
                  setDrawing(true);
                  setTool('pen');
                  setStatus('');
                  setError('');
                }}
                disabled={busy !== null}
              >
                {busy === 'apply' ? <Spinner /> : hasEdits ? <CheckIcon /> : <DrawIcon />}
              </Button>
            ) : null}

            {editable ? (
              <Button
                size="icon"
                variant="outline"
                aria-label="Trim to view"
                title="Trim to view"
                onClick={trimToView}
                disabled={busy !== null}
              >
                <TrimIcon />
              </Button>
            ) : null}

            {trimmed && (
              <Button
                variant="outline"
                onClick={() => {
                  annotationRef.current?.clear();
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

            <div className="ml-auto flex shrink-0 items-center gap-5 mouse:gap-2 mouse:[&>button]:w-7 mouse:[&>button]:justify-items-end mouse:[&>button]:px-0">
              <Button
                size="icon"
                variant="outline"
                aria-label="Copy image"
                title="Copy image"
                onClick={() =>
                  run('copy', 'Could not copy image', (blob) => copyImage(blob, shown.name))
                }
                disabled={busy !== null}
              >
                <CopyIcon />
              </Button>
              {/* Copy and the file verbs leave the same way, so they share one corner. */}
              {file.cells}
            </div>
          </div>
        </div>
      )}
    </div>
  );

  return createPortal(viewer, document.body);
}
