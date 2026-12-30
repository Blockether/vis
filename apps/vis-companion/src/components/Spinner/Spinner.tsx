import type { VariantProps } from 'class-variance-authority';
import { forwardRef, type HTMLAttributes } from 'react';

import { cn } from '@/lib/utils';
import type { ViewSpinnerVariant } from '@/lib/wire.generated';
import viewSchema from '../../../../../contract/schema/view.json';
import { LoadingIcon } from '@/components/Icons/Icons';
import { spinnerVariants } from './spinner-variants';

// Use the same frames and cadence as the terminal client.
const SPINNER_FRAMES: Readonly<Record<string, readonly string[]>> = Object.fromEntries(
  viewSchema.$defs.spinner_variant.oneOf.map((variant) => [variant.const, variant['x-vis-frames']]),
);

// Tailwind needs a literal class for each delay. Negative delays start each
// frame mid-cycle so the first paint shows one glyph.
const SPINNER_DELAYS = [
  '[animation-delay:-1000ms]',
  '[animation-delay:-900ms]',
  '[animation-delay:-800ms]',
  '[animation-delay:-700ms]',
  '[animation-delay:-600ms]',
  '[animation-delay:-500ms]',
  '[animation-delay:-400ms]',
  '[animation-delay:-300ms]',
  '[animation-delay:-200ms]',
  '[animation-delay:-100ms]',
];

type SpinnerProps = HTMLAttributes<HTMLSpanElement> & VariantProps<typeof spinnerVariants> & {
  pattern?: ViewSpinnerVariant;
};

// Only Live views request a specific frame pattern.
export const Spinner = forwardRef<HTMLSpanElement, SpinnerProps>(function Spinner(
  { variant, pattern, className, ...props },
  ref,
) {
  return (
    <span ref={ref} data-slot="spinner" aria-hidden="true" className={cn(spinnerVariants({ variant }), className)} {...props}>
      {pattern ? (
        <>
          {SPINNER_FRAMES[pattern].map((frame, index) => (
            <span
              key={index}
              className={cn('col-start-1 row-start-1 animate-spinner-frame opacity-0 motion-reduce:hidden', SPINNER_DELAYS[index])}
            >
              {frame}
            </span>
          ))}
          <span className="col-start-1 row-start-1 hidden motion-reduce:block">●</span>
        </>
      ) : (
        <LoadingIcon />
      )}
    </span>
  );
});
Spinner.displayName = 'Spinner';
