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
import { overlayLayer, sessionLayer } from '@/lib/ui/layers';
import { AttachImageContext } from '@/lib/attach-image';
import { PEN_COLORS, contrastingText, flattenAnnotations, type Tool } from '@/lib/annotate';
import { copyImage } from '@/lib/image-share';
import { editedFilename } from '@/lib/image-file';
import { isAppForeground, isKeyboardInputElement } from '@/lib/viewport';
import { partPixels, type Rect } from '@/lib/zoom-pan';
import { useZoomPan, ZOOM_FRAME_CLASS, ZOOMED_CLASS } from '@/lib/zoom-surface';
import {
  AnnotationLayer,
  HistoryButtons,
  ToolPicker,
  EditorSlider,
  WidthSlider,
  type AnnotationSurface,
  type MarkStyle,
} from '@/components/AnnotationLayer/AnnotationLayer';
import {
  ChevronIcon,
  CloseIcon,
  CopyIcon,
  ShareIcon,
  SaveIcon,
  EditTextIcon,
  RedrawStrokeIcon,
  TrashIcon,
  TrimIcon,
} from '@/components/Icons/Icons';
import { useFileActions } from '@/lib/file-actions';
import { ColorPicker } from '@/components/ColorPicker/ColorPicker';
import { Button } from '@/components/Button/Button';
import { DropdownMenuContent, DropdownMenuItem } from '@/components/DropdownMenu/DropdownMenu';
import { COMPACT_MENU, PANEL_SIZES } from '@/lib/ui/menu-sizes';
import { CropFrame, CropTools } from '@/components/CropFrame/CropFrame';
import { cropTransform, initialCrop, type CropOptions } from '@/lib/crop';
import { Spinner } from '@/components/Spinner/Spinner';
import { cn } from '@/lib/utils';
import { useGalleryStep, type GalleryPicture } from '@/lib/gallery-state';
import type { PictureSize } from '@/lib/media-frame';
import { useStickyOverlay } from '@/lib/sticky-overlay';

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
  /** The size of the picture in pixels, once it has loaded. */
  onSize?: (size: PictureSize) => void;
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
  onSize,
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
  // A picture laid out in a carousel is one step of its gallery. An
  // EDITABLE one is not: `onApply` hands the flattened result back to the slot
  // THIS trigger owns, so a viewer that had walked to a neighbour would send
  // the wrong picture back to it.
  const step = useGalleryStep(onApply ? undefined : galleryAt, {
    src,
    name: alt,
  }, open);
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
          onLoad={onSize && ((event) => {
            const { naturalWidth: width, naturalHeight: height } = event.currentTarget;
            if (width > 0 && height > 0) onSize({ width, height });
          })}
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
  const { viewportRef, transformedRef, handlers, apply, reset, transformRef } = useZoomPan({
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

  async function trim(image: HTMLImageElement, part: Rect) {
    const options = cropTransform(editor.options);
    const layer = annotationRef.current;
    const transform = options.turns !== 0 || options.flipped;
    const blob = await flattenAnnotations(image, transform ? layer?.canvas() ?? null : null, part, options);
    const size = partPixels(part, image.naturalWidth, image.naturalHeight);
    if (options.turns % 2) [size.width, size.height] = [size.height, size.width];
    const cropMarks = (url: string) => layer?.crop(
      part.x * image.naturalWidth, part.y * image.naturalHeight, size.width, size.height, url, transform,
    );
    return { blob, size, cropMarks };
  }

  async function applyCrop() {
    const image = imageRef.current;
    const part = crop;
    if (!image || !part) return;
    setBusy('trim');
    setError('');
    setStatus('Trimming…');
    try {
      const { blob, size, cropMarks } = await trim(image, part);
      const url = URL.createObjectURL(blob);
      trimUrlsRef.current.push(url);
      cropMarks(url);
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
      aria-description={`Zoom ${Math.round(scale * 100)}%`}
    >
      <div className="absolute inset-0 overflow-hidden bg-panel has-[canvas:active]:[&>[data-slot=viewer-footer]]:invisible">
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

        {widthSlider && editor.panel === null && (
          <div data-slot="viewer-size"
            className="absolute right-2 top-1/2 h-[min(13rem,calc(100cqh-9rem))] -translate-y-1/2 bg-panel py-(--layout-sm)">
            {widthSlider}
          </div>
        )}
        <SelectionOverlay editor={editor} />

        <ImageActions {...{
          editor, shown, onClose, editable, gallery, stepTo, step, hasEdits, applyName, applyEdit, busy, run,
          file,
        }}>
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

const viewerBar = 'absolute inset-x-0 top-[env(safe-area-inset-top)] edge-start edge-end flex h-(--layout-header) items-center icon-row';
const settingsClass = cn(PANEL_SIZES.menu.className, 'max-w-[calc(100cqw-1rem)] space-y-(--layout-sm) overflow-clip py-(--layout-md)');

function SelectionTools({ isText, onEdit, onDelete }: {
  isText: boolean;
  onEdit: () => void;
  onDelete: () => void;
}) {
  const EditIcon = isText ? EditTextIcon : RedrawStrokeIcon;
  const editLabel = isText ? 'Edit text' : 'Redraw stroke';
  const strip = useRef<HTMLDivElement>(null);
  useLayoutEffect(() => {
    const tools = strip.current;
    const viewer = tools?.parentElement;
    const box = viewer?.querySelector('[data-slot="selection-box"]');
    const picture = box?.parentElement;
    if (!tools || !viewer || !box || !picture) return;

    // Leave room for the resize handles, the size slider and the bottom actions.
    const position = () => {
      const frame = viewer.getBoundingClientRect();
      const bounds = box.getBoundingClientRect();
      const right = bounds.right - frame.left;
      const above = bounds.top - frame.top - tools.offsetHeight - 12;
      const below = bounds.bottom - frame.top + 12;
      const left = Math.max(8, Math.min(right - tools.offsetWidth, frame.width - tools.offsetWidth - 64));
      const top = Math.max(44, Math.min(above >= 44 ? above : below, frame.height - tools.offsetHeight - 64));
      tools.style.left = left + 'px';
      tools.style.top = top + 'px';
    };
    position();
    const changes = new MutationObserver(position);
    changes.observe(box, { attributes: true });
    changes.observe(picture, { attributes: true });
    const resize = new ResizeObserver(position);
    resize.observe(viewer);
    resize.observe(picture);
    return () => {
      changes.disconnect();
      resize.disconnect();
    };
  }, []);

  return (
    <div ref={strip} className="absolute flex h-9 items-center gap-(--layout-xl) bg-panel px-(--layout-md)" role="group" aria-label="Selection tools">
      <Button nativeClick size="icon" variant="outline" aria-label={editLabel} title={editLabel} onClick={onEdit}>
        <EditIcon className="size-(--icon-action)" />
      </Button>
      <Button nativeClick size="icon" variant="destructive" aria-label="Delete selection" title="Delete"
        aria-keyshortcuts="Delete Backspace" onClick={onDelete}>
        <TrashIcon className="size-(--icon-action)" />
      </Button>
    </div>
  );
}

/** Crop turns the picture in its frame. A quarter turn swaps the size limits. */
function cropLayout(options: CropOptions) {
  const { turns, flipped } = cropTransform(options);
  const height = 'calc(100cqh - var(--layout-header) - env(safe-area-inset-top) - env(safe-area-inset-bottom) - 48px)';
  const sideways = turns % 2 === 1;
  return {
    stage: {
      translate: '0 -24px',
      rotate: -90 * turns + 'deg',
      scale: flipped ? (sideways ? '1 -1' : '-1 1') : undefined,
    },
    picture: { maxWidth: sideways ? height : '100cqw', maxHeight: sideways ? '100cqw' : height },
  };
}

function ViewerAnnotations({ editor, active, zoom, onCropRestore }: {
  editor: ReturnType<typeof useImageEditor>;
  active: boolean;
  zoom: number;
  onCropRestore: (url: string | null) => void;
}) {
  const {
    panel, redrawing, setPanel, imageRef, annotationRef, penColor, textColor, tool,
    setSelection, setStrokeCount, setCanUndo, setCanRedo,
  } = editor;
  return (
    <AnnotationLayer
      ref={annotationRef}
      active={active}
      redraw={redrawing}
      color={penColor}
      textColorAt={(x, y) => {
        if (textColor) return textColor;
        const image = imageRef.current;
        return contrastingText(image && imageColourAt(image, x, y));
      }}
      tool={tool}
      zoom={zoom}
      onCropRestore={onCropRestore}
      onSelectionChange={(style) => {
        setSelection(style);
        if (!style && (panel === 'colour' || redrawing)) setPanel(null);
      }}
      onStrokesChange={setStrokeCount}
      onUndoChange={setCanUndo}
      onRedoChange={setCanRedo}
      label="Image annotation layer"
      className="absolute inset-0 size-full"
    />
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
  const { panel, redrawing, crop, setPanel, imageRef, setCrop } = editor;
  const cropStyles = crop ? cropLayout(editor.options) : null;
  return (
    <div
      data-slot="viewer-stage"
      className={cn(
        'absolute inset-0 grid grid-cols-1 grid-rows-1 cursor-grab place-items-center active:cursor-grabbing',
        editable && 'bg-edge-strong/80',
        (panel === 'sample' || redrawing) && 'cursor-crosshair [&_*]:cursor-crosshair',
        'top-[calc(var(--layout-header)+env(safe-area-inset-top))] bottom-[env(safe-area-inset-bottom)]',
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
          ...cropStyles?.stage,
        } : undefined}>
        <img
          ref={imageRef}
          src={shown.src}
          alt={shown.name}
          draggable={false}
          onLoad={fitAnnotations}
          style={cropStyles?.picture}
          className="block max-h-[calc(100cqh-var(--layout-header)-env(safe-area-inset-top)-env(safe-area-inset-bottom))] max-w-[100cqw] select-none object-contain"
        />
        {editable && (
          <ViewerAnnotations editor={editor} active={drawing} zoom={scale}
            onCropRestore={(url) => {
              setTrimmed(url ? { src: url, name: untrimmed.name } : null);
              reset();
              setStatus('');
              setError('');
            }} />
        )}
        {crop && <CropFrame area={crop} onChange={setCrop} options={editor.options} />}
      </div>
      {children}
    </div>
  );
}

function ViewerFloat({ children }: { children: ReactNode }) {
  return (
    <div data-slot="viewer-float" className="flex h-9 items-center bg-panel px-(--layout-md) text-white last:ml-auto">
      {children}
    </div>
  );
}

function ImageActions({
  children,
  editor, shown, onClose, editable, gallery, stepTo, step, hasEdits, applyName, applyEdit, busy, run,
  file,
}: {
  editor: ReturnType<typeof useImageEditor>;
  children: ReactNode;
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
        <Button size="icon" variant={redrawing ? 'cancel' : 'outline'}
          className={cropping ? 'invisible' : undefined} disabled={cropping}
          aria-label={redrawing ? 'Cancel redraw' : `Close ${shown.name}`}
          title={redrawing ? 'Cancel redraw' : 'Close'}
          onClick={redrawing ? () => setPanel(null) : onClose}>
          <CloseIcon className="size-(--icon-action)" />
        </Button>
      </div>
      <div data-slot="viewer-footer" inert={cropping}
        className="pointer-events-none absolute inset-x-0 edge-start edge-end bottom-[calc(env(safe-area-inset-bottom)+0.75rem)] flex h-(--layout-header) items-center inert:invisible [&>*]:pointer-events-auto">
        {editable && (
          <ViewerFloat>
            <HistoryButtons
              canUndo={canUndo}
              canRedo={canRedo}
              onUndo={() => annotationRef.current?.undo()}
              onRedo={() => annotationRef.current?.redo()}
            />
          </ViewerFloat>
        )}
        <ViewerFloat>
          <div data-slot="viewer-file-actions" className="relative flex shrink-0 items-center gap-(--layout-lg)">
            <Button size="icon" variant="outline" aria-label="Share" title="Share" aria-haspopup="menu"
              className="aria-expanded:text-accent-ink" aria-expanded={editor.panel === 'share'}
              onClick={() => editor.togglePanel('share')}>
              <ShareIcon className="size-(--icon-action)" />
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
            {editable && (
              <>
                <span role="separator" aria-orientation="vertical" className="pointer-events-none h-5 w-px bg-current opacity-(--divider-opacity)" />
                <Button size="icon" nativeClick aria-label={applyName} title={applyName}
                  onClick={() => void applyEdit()} disabled={cropping || busy !== null}>
                  {busy === 'apply' ? <Spinner /> : <SaveIcon className="size-(--icon-action)" />}
                </Button>
              </>
            )}
          </div>
        </ViewerFloat>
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
  const { panel, tool, setPanel, annotationRef, setTextColor, setTool, crop, togglePanel } = editor;
  return (
    <div className="absolute left-1/2 flex h-(--layout-header) w-fit -translate-x-1/2 items-center">
      <div className="absolute top-full left-1/2 -translate-x-1/2">
        {editable && panel === 'colour' && (
          <DropdownMenuContent size="sm" label="Image colours"
            className={settingsClass}>
            {colours}
          </DropdownMenuContent>
        )}
      </div>
      <div data-slot="viewer-island" inert={!!crop}
        className="flex items-center icon-row inert:[&>div]:opacity-(--disabled-muted-opacity) inert:[&>button:last-child]:opacity-(--disabled-muted-opacity)">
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
              <TrimIcon className="size-(--icon-action)" />
            </Button>
            <Button size="icon" variant="outline" className="aria-expanded:outline aria-expanded:outline-offset-2 aria-expanded:outline-white" aria-label="Pen colour" title="Pen colour" aria-expanded={panel === 'colour'} onClick={() => togglePanel('colour')}>
              <span aria-hidden="true" className="block size-(--icon-action) border border-edge-strong" style={{ backgroundColor: editor.activeColor }} />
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
    selection, annotationRef, tool, setTextColor, setPenColor,
    setPanel, imageRef, activeColor,
  } = editor;
  const widthSlider = selection !== null && (selection.fontSize !== undefined ? (
    <EditorSlider label="Font size" min={12} max={Math.max(192, selection.fontSize)} step={1}
      amount={selection.fontSize} valueText={selection.fontSize + 'px'}
      onChange={(fontSize, continuing) => annotationRef.current?.styleSelection({ fontSize }, continuing)} />
  ) : (
    <WidthSlider size={selection.size}
      onSize={(size, continuing) => annotationRef.current?.styleSelection({ size }, continuing)} />
  ));
  function changeColour(colour: string) {
    if (selection) annotationRef.current?.styleSelection({ color: colour });
    else if (tool === 'text') setTextColor(colour);
    else setPenColor(colour);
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
    setPanel('colour');
  }

  const colours = (
    <DropdownMenuItem className={cn(COMPACT_MENU.item, 'flex-wrap gap-y-0 py-0')}>
      <ColorPicker inline label="Custom colour"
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

function SelectionOverlay({ editor }: { editor: ReturnType<typeof useImageEditor> }) {
  const { panel, setPanel, selection, deleteSelection, annotationRef } = editor;
  return (
    <>
      {panel === 'sample' && (
        <Button nativeClick variant="cancel" className="absolute top-16 left-1/2 -translate-x-1/2 whitespace-nowrap bg-input"
          onClick={() => setPanel(null)}>Pick a colour · Cancel</Button>
      )}
      {selection && panel === null && (
        <SelectionTools onDelete={deleteSelection}
          isText={selection.fontSize !== undefined}
          onEdit={() => selection.fontSize === undefined ? setPanel('redraw') : annotationRef.current?.editText()} />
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
  const [panel, setPanel] = useState<'share' | 'colour' | 'shapes' | 'sample' | 'redraw' | null>(null);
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
    activeColor, strokeCount, setStrokeCount, panel, setPanel, redrawing,
    deleteSelection, togglePanel,
  };
}
