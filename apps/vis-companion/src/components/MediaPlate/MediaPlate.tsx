import { type ReactNode } from 'react';
import { mediaCaptionClass, mediaFrameClass, mediaLineClass, plateFit, type PictureSize } from '@/lib/media-frame';
import { cn } from '@/lib/utils';

/**
 * ONE picture on its own plate: the reserved frame from `lib/media-frame` with
 * the caption strip docked under it.
 *
 * The frame is a WRAPPER, never a class list handed to whatever paints inside
 * it. `ExpandableImage`'s trigger spells `border-0 bg-transparent` on itself,
 * so the rail that put `border border-code-edge bg-code` on that same element
 * lost its border to Tailwind's emission order — which is why a picture the
 * human sent had no frame while the artifact the model produced two rows below
 * it did. The face lives here and at no call site.
 */
export function MediaPlate({
  name,
  meta,
  action,
  size,
  children,
}: {
  /** The caption's file name. Without one or an `action` the plate carries no caption at all. */
  name?: string;
  /** The caption's right half, e.g. `PNG · 287KB`. */
  meta?: string;
  /** A control docked at the caption's end, e.g. a clip's `MediaShareButton`. */
  action?: ReactNode;
  /** Only for a picture: its own size, or `null` until it is known. See `plateFit`. */
  size?: PictureSize | null;
  children: ReactNode;
}) {
  const fit = plateFit(size);
  return (
    // The gap over a picture is the transcript's own rhythm, spelled ONCE: the
    // block that opens a step takes the stack's gap and adds none of its own,
    // or the whitespace above a gallery and the whitespace below it stop
    // matching.
    <figure className="mt-(--layout-control) min-w-0 first:mt-0">
      <div className={mediaFrameClass} style={fit}>
        {children}
      </div>
      {name || action ? (
        // A picture can be narrower than its name, so its caption is a line and not a docked strip.
        <figcaption className={size === undefined ? mediaCaptionClass : mediaLineClass}>
          <span className={cn('min-w-0 truncate', size === undefined && 'flex-1')}>{name}</span>
          {meta ? <span className="shrink-0 casing-heading spacing-caps">{meta}</span> : null}
          {meta && action ? <CaptionRule /> : null}
          {action}
        </figcaption>
      ) : null}
    </figure>
  );
}

/** Separates the facts of a caption from its control. */
export function CaptionRule() {
  return <span aria-hidden="true" data-caption-rule className="h-3.5 shrink-0 border-l border-field-edge" />;
}
