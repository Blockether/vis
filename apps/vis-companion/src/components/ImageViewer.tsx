import {
  useCallback,
  useContext,
  useEffect,
  useEffectEvent,
  useLayoutEffect,
  useMemo,
  useRef,
  useState,
  type ReactNode,
} from 'react';
import { createPortal } from 'react-dom';
import { overlayLayer, sessionLayer } from '@/components/ui/layers';
import { AttachImageContext } from '../lib/attach-image';
import { PEN_COLORS, contrastingText, flattenAnnotations, type Tool } from '../lib/annotate';
import { copyImage } from '../lib/image-share';
import { editedFilename } from '../lib/image-file';
import { isAppForeground, isKeyboardInputElement } from '../lib/viewport';
import { MAX_SCALE, MIN_SCALE, partPixels, type Rect } from '../lib/zoom-pan';
import { useZoomPan, ZOOM_FRAME_CLASS, ZOOMED_CLASS } from '../lib/zoom-surface';
import {
  AnnotationLayer,
  HistoryButtons,
  ToolPicker,
  EditorSlider,
  WidthSlider,
  type AnnotationSurface,
  type MarkStyle,
} from './AnnotationLayer';
import {
  ChevronIcon,
  CloseIcon,
  CopyIcon,
  ShareIcon,
  SaveIcon,
  DotsIcon,
  MoveMenuIcon,
  TextToolIcon,
  PenToolIcon,
  TrashIcon,
  TrimIcon,
} from './icons';
import { useFileActions } from './file-actions';
import { ColorPicker } from '@/components/ui/color-picker';
import { Button } from '@/components/ui/button';
import { DropdownMenuContent, DropdownMenuItem } from '@/components/ui/dropdown-menu';
import { COMPACT_MENU, PANEL_SIZES } from '@/components/ui/menu-sizes';
import { CropFrame, CropTools, cropTransform, initialCrop } from './CropFrame';
import { Spinner } from '@/components/ui/spinner';
import { cn } from '@/lib/utils';
import { useGalleryStep, type GalleryPicture } from '../lib/gallery-state';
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
  const imageFrame = cn(children ? 'flex min-w-0 items-center gap-(--layout-compact)' : 'block', frameClassName);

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

  const editor = useImageEditor();
  const { imageRef, annotationRef, crop, setCrop, tool, strokeCount } = editor;
  const [busy, setBusy] = useState<'copy' | 'apply' | 'trim' | null>(null);
  const [status, setStatus] = useState('');
  const [error, setError] = useState('');
  // A gallery of one is not a gallery: nothing to step to, so no stepper, no
  // arrow keys and no position to report.
  const {
    gallery, setShownSrc, trimmed, setTrimmed, trimUrlsRef, dropTrim, step, untrimmed,
  } = useGallery({ pictures, src, at, name });
  const attach = useContext(AttachImageContext);
  const editable = onApply !== undefined || attach !== null;
  const { drawing, shown, hasEdits } = imageEditState({ editable, crop, tool, strokeCount, trimmed, untrimmed });

  /**
   * Walk to another picture of the same gallery.
   *
   * A step lands on a NEW picture, so it starts the way an opened one does:
   * fitted, unzoomed, and without the previous picture's strokes floating over
   * bytes they were never drawn on. An edit therefore holds the viewer still —
   * an arrow key mid-sketch would throw the sketch away.
   */
  function stepTo(next: number) {
    if (!gallery || hasEdits) return;
    const target = Math.min(Math.max(next, 0), gallery.length - 1);
    if (target === step) return;
    annotationRef.current?.clear();
    dropTrim();
    setStatus('');
    setError('');
    setShownSrc(gallery[target].src);
  }

  // The zoom, the pan and the swipe are the ones a PDF page takes too
  // (`lib/zoom-surface`). A new picture opens fitted.
  const [scale, setScale] = useState(1);
  const { viewportRef, transformedRef, handlers, labelRef, apply, reset, zoomBy, transformRef } = useZoomPan({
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

  // Fit the whole picture for the handles. Cancel returns to the previous view.
  const beforeCrop = useRef<typeof transformRef.current | null>(null);
  function beginCrop() {
    beforeCrop.current = transformRef.current;
    reset();
    editor.setPanel(null);
    annotationRef.current?.deselect();
    setError('');
    editor.setOptions(initialCrop);
    setCrop({ x: 0.1, y: 0.1, width: 0.8, height: 0.8 });
  }
  function cancelCrop() {
    if (busy === 'trim') return;
    if (beforeCrop.current) apply(beforeCrop.current);
    beforeCrop.current = null;
    setCrop(null);
  }

  // Left and right are what a reader already presses in front of a gallery,
  // on a phone keyboard as much as on a desktop one, so the viewer answers
  // them instead of making the reader close it once per picture.
  useViewerKeyboard({ editor, editable, onClose, stepTo, step, cancelCrop });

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
      const transformOptions = cropTransform(editor.options);
      const { turns, flipped } = transformOptions;
      const layer = annotationRef.current;
      const transform = turns !== 0 || flipped;
      const blob = await flattenAnnotations(image, transform ? layer?.canvas() ?? null : null, part, transformOptions);
      const url = URL.createObjectURL(blob);
      trimUrlsRef.current.push(url);
      const size = partPixels(part, image.naturalWidth, image.naturalHeight);
      if (turns % 2) [size.width, size.height] = [size.height, size.width];
      if (layer) layer.crop(
        part.x * image.naturalWidth, part.y * image.naturalHeight, size.width, size.height, url, transform,
      );
      beforeCrop.current = null;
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
  }, () => editor.setPanel(null));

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
   * here.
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
    zoomBy((Math.round(next * 100) / 100) / transformRef.current.scale);
  };

  const { host, position } = within === 'session' ? sessionLayer() : overlayLayer();
  const { widthSlider, sampleColour, colours } = useAnnotationControls({ editor, setError });
  const viewer = (
    <dialog open
      // The editor covers the session pane, not the window: the session list
      // stays in reach. The pane is the size container, so the picture's cap
      // reads the pane's size, not the screen's.
      className={`${position} inset-0 z-[100] isolate bg-panel text-white [container-type:size]`}
      aria-modal="true"
      aria-label={`${shown.name} image viewer`}
    >
      <div className="absolute inset-0 overflow-hidden bg-panel"
        style={{ '--zoom-width': crop ? '0px' : '2.75rem' } as React.CSSProperties}>
        <ImageFeedback {...{ status, gallery, step, error }} />

        {/* Keep the image below the header in both modes. */}
        <ImageViewport {...{
          editor, editable, handlers, sampleColour, viewportRef, transformedRef, scale, shown, fitAnnotations,
          drawing, setTrimmed, untrimmed, reset, setStatus, setError,
        }}>
          {crop && <CropTools options={editor.options} change={editor.setOptions}
            imageRef={imageRef} area={crop} onChange={setCrop}
            cancel={cancelCrop} apply={applyCrop} busy={busy !== null} />}
        </ImageViewport>

        <SelectionOverlay {...{ editor, colours }} />

        {!crop && (
          <div data-slot="viewer-zoom"
            className="absolute left-0 top-[calc(var(--layout-header)+env(safe-area-inset-top))] bottom-[calc(var(--layout-header)+env(safe-area-inset-bottom))] flex w-(--zoom-width) items-center justify-center">
            <EditorSlider label="Zoom" amount={zoomShare} onChange={zoomTo} valueText={`${Math.round(scale * 100)}%`}>
              <Button variant="plain" nativeClick onClick={reset} aria-label="Reset zoom" title="Fit">
                <span ref={labelRef}>{Math.round(scale * 100)}%</span>
              </Button>
            </EditorSlider>
          </div>
        )}

        <ImageActions {...{
          editor, shown, onClose, editable, gallery, stepTo, step, hasEdits, applyName, applyEdit, busy, run,
          file,
        }} widthSlider={widthSlider}>
          <ImageTools {...{
            editor, beginCrop, editable, colours, busy,
          }} />
        </ImageActions>
        <div className="pointer-events-none absolute inset-x-0 top-[calc(4rem+env(safe-area-inset-top))] z-30">
          {file.notice}
        </div>
      </div>
    </dialog>
  );

  return createPortal(viewer, host);
}

// Composite the picture and the ink at one pixel, excluding editor controls.
function imageColourAt(image: HTMLImageElement, x: number, y: number) {
  const pixel = document.createElement('canvas');
  pixel.width = pixel.height = 1;
  const context = pixel.getContext('2d');
  if (!context) return null;
  try {
    context.drawImage(image, Math.floor(x * image.naturalWidth), Math.floor(y * image.naturalHeight), 1, 1, 0, 0, 1, 1);
    const ink = image.parentElement?.querySelector('canvas');
    if (ink) context.drawImage(ink, Math.floor(x * ink.width), Math.floor(y * ink.height), 1, 1, 0, 0, 1, 1);
    const data = context.getImageData(0, 0, 1, 1).data;
    if (!data[3]) return null;
    return '#' + Array.from(data.slice(0, 3), byte => byte.toString(16).padStart(2, '0')).join('');
  } catch {
    // Cross-origin pictures may be visible but unreadable.
    return null;
  }
}

const viewerBar = 'absolute inset-x-4 top-[env(safe-area-inset-top)] flex h-(--layout-header) items-center icon-row';
const settingsClass = cn(PANEL_SIZES.menu.className, 'max-w-[calc(100cqw-1rem)] space-y-(--layout-sm) overflow-clip');

function placeMenu(list: HTMLElement, frame: DOMRect, left: number, top: number) {
  const x = Math.max(8, Math.min(left, frame.width - list.offsetWidth - 8));
  const y = Math.max(56, Math.min(top, frame.height - 64 - list.offsetHeight));
  list.style.left = x + 'px';
  list.style.top = y + 'px';
  return { x, y };
}

function SelectionTools({ open, onToggle, isText, onEdit, onDelete, colours }: {
  open: boolean;
  onToggle: () => void;
  isText: boolean;
  onEdit: () => void;
  onDelete: () => void;
  colours: ReactNode;
}) {
  const editLabel = isText ? 'Edit text' : 'Redraw stroke';
  const EditIcon = isText ? TextToolIcon : PenToolIcon;
  const trigger = useRef<HTMLButtonElement>(null);
  const toolbar = useRef<HTMLDivElement>(null);
  const menu = useRef<HTMLDivElement>(null);
  const manual = useRef<{ x: number; y: number } | null>(null);
  const drag = useRef<{ id: number; dx: number; dy: number } | null>(null);
  function moveMenu(left: number, top: number) {
    const action = toolbar.current;
    const frame = action?.parentElement?.getBoundingClientRect();
    if (!frame || !action || !menu.current) return;
    manual.current = placeMenu(menu.current, frame, left - frame.left, top - frame.top);
  }
  useLayoutEffect(() => {
    if (!open) {
      manual.current = null;
      drag.current = null;
    }
    const action = toolbar.current;
    const viewer = action?.parentElement;
    const box = viewer?.querySelector('[data-slot="selection-box"]');
    const picture = box?.parentElement;
    const dots = trigger.current;
    if (!dots || !viewer || !box || !picture) return;

    // Align the first dot with the corner. Include the layout margin in the
    // menu anchor and keep the hit area clear of the resize handle.
    const positionTrigger = () => {
      const frame = viewer.getBoundingClientRect();
      const bounds = box.getBoundingClientRect();
      const gap = parseFloat(getComputedStyle(dots).marginLeft) || 0;
      const left = Math.max(0, Math.min(bounds.right - frame.left, frame.width - 16 - gap));
      const top = Math.max(0, Math.min(bounds.top - frame.top - 3, frame.height - 16));
      dots.style.left = left + 'px';
      dots.style.top = top + 'px';
      return { frame, left: left + gap, top };
    };
    let anchor = positionTrigger();
    const positionMenu = () => {
      const { frame, left, top } = anchor;
      const list = menu.current;
      if (!list) return;
      if (manual.current) {
        manual.current = placeMenu(list, frame, manual.current.x, manual.current.y);
        return;
      }
      const corner = top + 3;
      const above = corner - 8 - list.offsetHeight;
      placeMenu(list, frame, left - list.offsetWidth, above >= 56 ? above : corner + 20);
    };
    positionMenu();
    // Only the dots follow a growing mark. The slider stays under the pointer.
    const selectionChanges = new MutationObserver(positionTrigger);
    selectionChanges.observe(box, { attributes: true });
    const changes = new MutationObserver(() => {
      anchor = positionTrigger();
      positionMenu();
    });
    changes.observe(picture, { attributes: true });
    const resize = new ResizeObserver(() => {
      // The first resize notification can arrive after the slider has moved.
      const next = positionTrigger();
      if (next.frame.width !== anchor.frame.width || next.frame.height !== anchor.frame.height) anchor = next;
      positionMenu();
    });
    resize.observe(viewer);
    resize.observe(picture);
    if (menu.current) resize.observe(menu.current);
    return () => {
      selectionChanges.disconnect();
      changes.disconnect();
      resize.disconnect();
    };
  }, [open]);

  const handle = (
    <Button nativeClick size="icon" variant="ghost" aria-label="Move menu" title="Move menu"
      className="touch-none cursor-grab active:cursor-grabbing after:size-8"
      onPointerDown={(event) => {
        const rect = menu.current?.getBoundingClientRect();
        if (!rect || event.button !== 0 || drag.current) return;
        event.currentTarget.setPointerCapture(event.pointerId);
        drag.current = { id: event.pointerId, dx: event.clientX - rect.left, dy: event.clientY - rect.top };
      }}
      onPointerMove={(event) => {
        const grab = drag.current;
        if (grab?.id === event.pointerId) moveMenu(event.clientX - grab.dx, event.clientY - grab.dy);
      }}
      onPointerUp={() => { drag.current = null; }}
      onLostPointerCapture={() => { drag.current = null; }}
      onKeyDown={(event) => {
        const rect = menu.current?.getBoundingClientRect();
        if (!rect || !event.key.startsWith('Arrow')) return;
        event.preventDefault();
        event.stopPropagation();
        const dx = event.key === 'ArrowLeft' ? -16 : event.key === 'ArrowRight' ? 16 : 0;
        const dy = event.key === 'ArrowUp' ? -16 : event.key === 'ArrowDown' ? 16 : 0;
        moveMenu(rect.left + dx, rect.top + dy);
      }}>
      <MoveMenuIcon className="size-4" />
    </Button>
  );
  return (
    <div ref={toolbar} className="absolute left-0 top-0">
      <Button ref={trigger} nativeClick size="icon" variant="ghost" aria-label="Selection actions" title="Selection actions"
        aria-expanded={open} className="absolute ml-(--layout-compact) after:left-0 after:translate-x-0" onClick={onToggle}>
        <DotsIcon className="size-4" />
      </Button>
      {open && (
        <DropdownMenuContent ref={menu} size="sm" label="Selection tools"
          className={cn(settingsClass, 'absolute z-10')}>
          <div className="flex items-start pr-(--layout-menu-inset)">
            <DropdownMenuItem size="sm" className={cn(COMPACT_MENU.item, 'flex-1')} title={editLabel} aria-label={editLabel}
              icon={<EditIcon className="size-3 text-dialog-hint" />} onSelect={onEdit} />
            <div className="flex min-h-(--layout-menu-row) items-center">{handle}</div>
          </div>
          {colours}
          <DropdownMenuItem size="sm" className={COMPACT_MENU.item} title="Delete" aria-label="Delete selection"
            icon={<TrashIcon className="size-4" />} variant="destructive" aria-keyshortcuts="Delete Backspace" onSelect={onDelete} />
        </DropdownMenuContent>
      )}
    </div>
  );
}

function ImageViewport({
  children,
  editor, editable, handlers, sampleColour, viewportRef, transformedRef, scale, shown, fitAnnotations,
  drawing, setTrimmed, untrimmed, reset, setStatus, setError,
}: {
  editor: ReturnType<typeof useImageEditor>;
  editable: boolean;
  children: ReactNode;
  handlers: ReturnType<typeof useZoomPan>['handlers'];
  sampleColour: (clientX: number, clientY: number) => void;
  viewportRef: React.RefObject<HTMLDivElement | null>;
  transformedRef: React.RefObject<HTMLDivElement | null>;
  scale: number;
  shown: { src: string; name: string; };
  fitAnnotations: () => void;
  drawing: boolean;
  setTrimmed: React.Dispatch<React.SetStateAction<{ src: string; name: string; } | null>>;
  untrimmed: GalleryPicture;
  reset: () => void;
  setStatus: React.Dispatch<React.SetStateAction<string>>;
  setError: React.Dispatch<React.SetStateAction<string>>;
}) {
  const {
    panel, redrawing, crop, setPanel, imageRef, annotationRef, penColor, textColor, tool,
    setSelection, selectionOpen, setStrokeCount, setCanUndo, setCanRedo, setCrop,
  } = editor;
  const { turns, flipped } = cropTransform(editor.options);
  const cropHeight = 'calc(100cqh - var(--layout-header) - var(--layout-header) - env(safe-area-inset-top) - env(safe-area-inset-bottom) - 48px)';
  return (
    <div
      data-slot="viewer-stage"
      className={cn(
        'absolute inset-0 grid grid-cols-1 grid-rows-1 cursor-grab place-items-center active:cursor-grabbing',
        editable && 'bg-edge-strong/80',
        (panel === 'sample' || redrawing) && 'cursor-crosshair [&_*]:cursor-crosshair',
        'left-(--zoom-width)',
        'top-[calc(var(--layout-header)+env(safe-area-inset-top))] bottom-[calc(var(--layout-header)+env(safe-area-inset-bottom))]',
        ZOOM_FRAME_CLASS,
      )}
      {...(crop || panel === 'sample' ? {} : handlers)}
      // Reopen the menu only after the tap's click. WebKit can otherwise
      // send that click to a newly mounted command under the finger.
      onClickCapture={panel === 'sample' ? (event) => {
        event.stopPropagation();
        sampleColour(event.clientX, event.clientY);
      } : undefined}
      onPointerDownCapture={crop ? undefined : (event) => {
        if (panel === 'sample') {
          event.stopPropagation();
          return;
        }
        if (panel && !redrawing) {
          setPanel(null);
          event.stopPropagation();
          return;
        }
        if (event.target instanceof HTMLTextAreaElement) return;
        handlers.onPointerDownCapture(event);
      }}
      ref={viewportRef}
    >
      <div ref={transformedRef} className={cn('relative inline-block', ZOOMED_CLASS, editable && 'outline outline-muted')}
        style={editable ? {
          outlineWidth: 1 / scale,
          ...(crop && {
            translate: '0 -24px',
            rotate: -90 * turns + 'deg',
            scale: flipped ? (turns % 2 ? '1 -1' : '-1 1') : undefined,
          }),
        } : undefined}>
        <img
          ref={imageRef}
          src={shown.src}
          alt={shown.name}
          draggable={false}
          onLoad={fitAnnotations}
          style={crop ? {
            maxWidth: turns % 2 ? cropHeight : '100cqw',
            maxHeight: turns % 2 ? '100cqw' : cropHeight,
          } : undefined}
          className="block max-h-[calc(100cqh-var(--layout-header)-var(--layout-header)-env(safe-area-inset-top)-env(safe-area-inset-bottom))] max-w-[calc(100cqw-var(--zoom-width))] select-none object-contain"
        />
        {editable ? (
          <AnnotationLayer
            ref={annotationRef}
            active={drawing}
            redraw={redrawing}
            color={penColor}
            textColorAt={(x, y) => {
              if (textColor) return textColor;
              const image = imageRef.current;
              return contrastingText(image && imageColourAt(image, x, y));
            }}
            tool={tool}
            zoom={scale}
            onCropRestore={(url) => {
              setTrimmed(url ? { src: url, name: untrimmed.name } : null);
              reset();
              setStatus('');
              setError('');
            }}
            onSelectionChange={(style) => {
              setSelection(style);
              if (!style && (selectionOpen || redrawing)) setPanel(null);
            }}
            onStrokesChange={setStrokeCount}
            onUndoChange={setCanUndo}
            onRedoChange={setCanRedo}
            label="Image annotation layer"
            className="absolute inset-0 size-full"
          />
        ) : null}
        {crop && <CropFrame area={crop} onChange={setCrop} options={editor.options} />}
      </div>
      {children}
    </div>
  );
}

function ImageActions({
  children, widthSlider,
  editor, shown, onClose, editable, gallery, stepTo, step, hasEdits, applyName, applyEdit, busy, run,
  file,
}: {
  editor: ReturnType<typeof useImageEditor>;
  children: ReactNode;
  widthSlider: ReactNode;
  shown: { src: string; name: string; };
  onClose: () => void;
  editable: boolean;
  gallery: GalleryPicture[] | null;
  stepTo: (next: number) => void;
  step: number;
  hasEdits: boolean;
  applyName: string;
  applyEdit: () => Promise<void>;
  busy: "copy" | "trim" | "apply" | null;
  run: (kind: "copy" | "apply", fallback: string, work: (blob: Blob) => Promise<string>) => Promise<void>;
  file: { cells: ReactNode; notice: ReactNode; };
}) {
  const cropping = editor.crop !== null;
  const { redrawing, setPanel, canUndo, canRedo, annotationRef } = editor;
  return (
    <>
      <div data-slot="viewer-bar" className={cn(viewerBar, 'justify-end')}>
        {children}
        <h2 className="sr-only">{shown.name}</h2>

        {gallery && (
          <div className="mr-auto flex items-center icon-row type-picture-count figures-table" role="group" aria-label="Pictures">
            <Button size="icon" variant="outline" aria-label="Previous picture" title="Previous picture" onClick={() => stepTo(step - 1)} disabled={hasEdits || step === 0}>
              <ChevronIcon back />
            </Button>
            <span className="whitespace-nowrap @max-xl:sr-only">{step + 1} of {gallery.length}</span>
            <Button size="icon" variant="outline" aria-label="Next picture" title="Next picture" onClick={() => stepTo(step + 1)} disabled={hasEdits || step === gallery.length - 1}>
              <ChevronIcon />
            </Button>
          </div>
        )}
        {editable && (
          <Button size="icon" nativeClick
            className={cropping ? 'invisible' : undefined}
            aria-label={applyName} title={applyName}
            onClick={() => void applyEdit()} disabled={cropping || busy !== null}>
            {busy === 'apply' ? <Spinner /> : <SaveIcon className="size-4" />}
          </Button>
        )}
        <Button size="icon" variant="outline"
          className={cropping ? 'invisible' : undefined} disabled={cropping}
          aria-label={redrawing ? 'Cancel redraw' : `Close ${shown.name}`}
          title={redrawing ? 'Cancel redraw' : 'Close'}
          onClick={redrawing ? () => setPanel(null) : onClose}>
          <CloseIcon className="size-4" />
        </Button>
      </div>
      <div data-slot="viewer-footer" inert={cropping}
        className="absolute inset-x-4 bottom-[env(safe-area-inset-bottom)] flex h-(--layout-header) items-center icon-row inert:opacity-40">
        {editable && (
          <HistoryButtons
            canUndo={canUndo}
            canRedo={canRedo}
            onUndo={() => annotationRef.current?.undo()}
            onRedo={() => annotationRef.current?.redo()}
          />
        )}
        {widthSlider && (
          <div className="absolute inset-x-16 flex items-center justify-center">
            {widthSlider}
          </div>
        )}
        <div data-slot="viewer-file-actions" className="relative ml-auto flex shrink-0 items-center">
          <Button size="icon" variant="outline" aria-label="Share" title="Share" aria-haspopup="menu"
            className="aria-expanded:text-accent-ink" aria-expanded={editor.panel === 'share'}
            onClick={() => editor.togglePanel('share')}>
            <ShareIcon className="size-4" />
          </Button>
          {editor.panel === 'share' && (
            <DropdownMenuContent size="sm" label="Share image" style={{ width: COMPACT_MENU.width }}
              className="absolute right-0 bottom-full z-30 mb-(--layout-md) max-w-[80cqw]"
              onKeyDown={event => {
                if (event.key !== 'ArrowUp' && event.key !== 'ArrowDown') return;
                event.preventDefault();
                const rows = [...event.currentTarget.querySelectorAll<HTMLButtonElement>('button:enabled')];
                const index = rows.indexOf(document.activeElement as HTMLButtonElement);
                rows[(index + (event.key === 'ArrowUp' ? -1 : 1) + rows.length) % rows.length]?.focus();
              }}>
              <DropdownMenuItem size="sm" role="menuitem" autoFocus aria-label="Copy image" className={COMPACT_MENU.item}
                disabled={busy !== null} onSelect={() => {
                  setPanel(null);
                  void run('copy', 'Could not copy image', (blob) => copyImage(blob, shown.name));
                }}>
                <CopyIcon />
                Copy image
              </DropdownMenuItem>
              {file.cells}
            </DropdownMenuContent>
          )}
        </div>
      </div>
    </>
  );
}

function ImageTools({ editor, beginCrop, editable, colours, busy }: {
  editor: ReturnType<typeof useImageEditor>;
  beginCrop: () => void;
  editable: boolean;
  colours: React.JSX.Element;
  busy: "copy" | "trim" | "apply" | null;
}) {
  const { panel, selectionOpen, tool, setPanel, annotationRef, setTextColor, setTool, crop, togglePanel } = editor;
  return (
    <div className="absolute left-1/2 flex h-(--layout-header) w-fit -translate-x-1/2 items-center">
      <div className="absolute top-full left-1/2 -translate-x-1/2">
        {editable && !selectionOpen && (
          <DropdownMenuContent hidden={panel !== 'colour'} size="sm" label="Image colours"
            className={settingsClass}>
            {colours}
          </DropdownMenuContent>
        )}
      </div>
      <div data-slot="viewer-island" inert={!!crop}
        className="flex items-center icon-row inert:[&>div]:opacity-40 inert:[&>button:last-child]:opacity-40">
        {editable && (
          <>
            <ToolPicker
              tool={tool}
              shapesOpen={panel === 'shapes'}
              onShapes={() => setPanel('shapes')}
              onTool={(next) => { annotationRef.current?.deselect(); setPanel(null); setTextColor(null); setTool(next); }}
            />
            <Button size="icon" variant="outline" className="aria-pressed:text-accent-ink" aria-pressed={!!crop}
              aria-label="Crop" title="Crop" disabled={busy !== null} onClick={beginCrop}>
              <TrimIcon className="size-4" />
            </Button>
            <Button size="icon" variant="outline" className="aria-expanded:outline aria-expanded:outline-offset-2 aria-expanded:outline-white" aria-label="Pen colour" title="Pen colour" aria-expanded={panel === 'colour'} onClick={() => togglePanel('colour')}>
              <span aria-hidden="true" className="block size-4 border border-edge-strong" style={{ backgroundColor: editor.activeColor }} />
            </Button>
          </>
        )}
      </div>
    </div>
  );
}

function useGallery({ pictures, src, at, name }: {
  pictures: GalleryPicture[] | undefined;
  src: string;
  at: number | undefined;
  name: string;
}) {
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
  return { gallery, setShownSrc, trimmed, setTrimmed, trimUrlsRef, dropTrim, step, untrimmed };
}

function useViewerKeyboard({ editor, editable, onClose, stepTo, step, cancelCrop }: {
  editor: ReturnType<typeof useImageEditor>;
  editable: boolean;
  onClose: () => void;
  stepTo: (next: number) => void;
  step: number;
  cancelCrop: () => void;
}) {
  const { panel, setPanel, crop, selection, deleteSelection, annotationRef } = editor;
  const keyDown = useEffectEvent((event: KeyboardEvent) => {
    // Text typed on the picture keeps its own keys: Escape, arrows, undo.
    if (event.target instanceof Element && isKeyboardInputElement(event.target)) return;
    if (event.key === 'Escape' && panel) {
      event.preventDefault();
      if (panel === 'share' && event.target instanceof Element) {
        event.target.closest('[data-slot="viewer-file-actions"]')?.querySelector<HTMLButtonElement>('[aria-haspopup="menu"]')?.focus();
      }
      setPanel(null);
      return;
    }
    if (crop) {
      if (event.key === 'Escape') cancelCrop();
      return;
    }
    if (selection && !event.isComposing && (event.key === 'Delete' || event.key === 'Backspace')) {
      event.preventDefault();
      event.stopPropagation();
      if (!event.repeat) deleteSelection();
      return;
    }
    if (selection && event.key === 'Escape') {
      event.preventDefault();
      annotationRef.current?.deselect();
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
      event.preventDefault();
      onClose();
    }
    // The width slider owns its own arrows.
    if (event.target instanceof Element && event.target.closest('input[type="range"], [role="slider"]')) return;
    if (event.key === 'ArrowLeft') stepTo(step - 1);
    if (event.key === 'ArrowRight') stepTo(step + 1);
  });
  useEffect(() => {
    const previousOverflow = document.body.style.overflow;
    document.body.style.overflow = 'hidden';
    window.addEventListener('keydown', keyDown, true);
    return () => {
      document.body.style.overflow = previousOverflow;
      window.removeEventListener('keydown', keyDown, true);
    };
  }, []);
}

function useAnnotationControls({ editor, setError }: {
  editor: ReturnType<typeof useImageEditor>;
  setError: React.Dispatch<React.SetStateAction<string>>;
}) {
  const {
    selection, annotationRef, tool, setTextColor, setPenColor, selectionOpen,
    setPanel, imageRef, panel, activeColor,
  } = editor;
  const widthSlider = selection !== null && (selection.fontSize !== undefined ? (
    <EditorSlider label="Font size" min={12} max={Math.max(192, selection.fontSize)} step={1}
      amount={selection.fontSize} valueText={selection.fontSize + 'px'}
      onChange={(fontSize, continuing) => annotationRef.current?.styleSelection({ fontSize }, continuing)} />
  ) : (
    <WidthSlider size={selection.size}
      onSize={(size, continuing) => annotationRef.current?.styleSelection({ size }, continuing)} />
  ));
  function changeColour(colour: string, preset = false) {
    if (selection) annotationRef.current?.styleSelection({ color: colour });
    else if (tool === 'text') setTextColor(colour);
    else setPenColor(colour);
    if (preset && !selectionOpen) setPanel(null);
  }

  function sampleColour(clientX: number, clientY: number) {
    const image = imageRef.current;
    if (!image) return;
    const rect = image.getBoundingClientRect();
    const x = (clientX - rect.left) / rect.width;
    const y = (clientY - rect.top) / rect.height;
    if (x < 0 || y < 0 || x >= 1 || y >= 1) return;
    const colour = imageColourAt(image, x, y);
    if (colour) changeColour(colour);
    else setError('Could not read the colour of this pixel');
    setPanel(selection ? 'selection' : 'colour');
  }

  const colours = (
    <DropdownMenuItem className={cn(COMPACT_MENU.item, 'flex-wrap gap-y-0 py-0')}>
      <ColorPicker key={panel === 'colour' ? 'open' : 'idle'} inline={panel === 'colour'} label="Custom colour" presets={PEN_COLORS}
        color={activeColor} onColor={changeColour} onPick={() => { setError(''); setPanel('sample'); }} />
    </DropdownMenuItem>
  );
  return { widthSlider, sampleColour, colours };
}

function ImageFeedback({ status, gallery, step, error }: {
  status: string;
  gallery: GalleryPicture[] | null;
  step: number;
  error: string;
}) {
  return (
    <>
      <div className="sr-only" aria-live="polite">
        {status || (gallery ? `${step + 1} of ${gallery.length}` : '')}
      </div>
      {error && (
        <div
          role="alert"
          className="absolute inset-x-4 top-[calc(4rem+env(safe-area-inset-top))] z-30 mx-auto max-w-lg border border-dialog-edge bg-warn-surface px-(--layout-md) py-(--layout-sm) text-center face-app type-media-badge text-answer-foreground shadow-float"
        >
          {error}
        </div>
      )}
    </>
  );
}

function SelectionOverlay({ editor, colours }: {
  editor: ReturnType<typeof useImageEditor>;
  colours: React.JSX.Element;
}) {
  const { panel, setPanel, selection, redrawing, selectionOpen, togglePanel, deleteSelection, annotationRef } = editor;
  return (
    <>
      {panel === 'sample' && (
        <Button nativeClick variant="plain" className="absolute top-16 left-1/2 -translate-x-1/2 whitespace-nowrap bg-input px-(--layout-md) py-(--layout-xs) text-white"
          onClick={() => setPanel(null)}>Pick a colour · Cancel</Button>
      )}
      {selection && panel !== 'sample' && !redrawing && (
        <SelectionTools open={selectionOpen} onToggle={() => togglePanel('selection')} onDelete={deleteSelection}
          isText={selection.fontSize !== undefined}
          onEdit={() => selection.fontSize === undefined ? setPanel('redraw') : annotationRef.current?.editText()}
          colours={colours} />
      )}
    </>
  );
}

function imageEditState({ editable, crop, tool, strokeCount, trimmed, untrimmed }: {
  editable: boolean;
  crop: Rect | null;
  tool: Tool;
  strokeCount: number;
  trimmed: { src: string; name: string; } | null;
  untrimmed: GalleryPicture;
}) {
  const drawing = editable && !crop && (tool !== 'select' || strokeCount > 0);
  const shown = trimmed ?? untrimmed;
  const hasEdits = strokeCount > 0 || trimmed !== null || crop !== null;
  return { drawing, shown, hasEdits };
}

function useImageEditor() {
  const imageRef = useRef<HTMLImageElement | null>(null);
  const annotationRef = useRef<AnnotationSurface | null>(null);
  const [canUndo, setCanUndo] = useState(false);
  const [canRedo, setCanRedo] = useState(false);
  const [penColor, setPenColor] = useState<string>(PEN_COLORS[1].value);
  // The picture opens to look at: the hand moves it until a tool is chosen.
  const [options, setOptions] = useState(initialCrop);
  const [crop, setCrop] = useState<Rect | null>(null);
  const [tool, setTool] = useState<Tool>('select');
  const [selection, setSelection] = useState<MarkStyle | null>(null);
  const [textColor, setTextColor] = useState<string | null>(null);
  const activeColor = selection?.color ?? (tool === 'text' ? textColor ?? penColor : penColor);
  const [strokeCount, setStrokeCount] = useState(0);
  const [panel, setPanel] = useState<'share' | 'colour' | 'shapes' | 'selection' | 'sample' | 'redraw' | null>(null);
  const selectionOpen = panel === 'selection';
  const redrawing = panel === 'redraw';
  function deleteSelection() {
    annotationRef.current?.deleteSelection();
    setPanel(null);
  }

  function togglePanel(next: NonNullable<typeof panel>) {
    setPanel((current) => current === next ? null : next);
  }
  return {
    imageRef, annotationRef, canUndo, setCanUndo, canRedo, setCanRedo, penColor, setPenColor, crop,
    options, setOptions, setCrop, tool, setTool, selection, setSelection, textColor, setTextColor,
    activeColor, strokeCount, setStrokeCount, panel, setPanel, selectionOpen, redrawing,
    deleteSelection, togglePanel,
  };
}
