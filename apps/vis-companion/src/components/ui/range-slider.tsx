import type { InputHTMLAttributes } from 'react';
import { cn } from '@/lib/utils';

/**
 * The range field's square track and thumb, with a finger-sized target. The input fills
 * its row, so the whole row takes a press; only the track paints the 4px line.
 */
export function RangeSlider({ className = '', ...props }: InputHTMLAttributes<HTMLInputElement>) {
  const vertical = props['aria-orientation'] === 'vertical';
  return (
    <span className={cn('flex min-h-(--layout-choice-height) min-w-0 items-center mouse:min-h-(--layout-choice-height)', className)}>
      <input
        data-slot="range-slider"
        type="range"
        className={cn(
          'w-full min-w-0 cursor-pointer appearance-none self-stretch rounded-none bg-transparent accent-accent disabled:cursor-not-allowed [&::-webkit-slider-runnable-track]:bg-edge-strong [&::-webkit-slider-runnable-track]:[background-image:var(--range-gradient,none)] [&::-moz-range-track]:bg-edge-strong [&::-moz-range-track]:[background-image:var(--range-gradient,none)] [&::-webkit-slider-thumb]:size-(--vis-range-thumb-size) [&::-webkit-slider-thumb]:appearance-none [&::-webkit-slider-thumb]:rounded-none [&::-webkit-slider-thumb]:border-0 [&::-webkit-slider-thumb]:bg-accent [&::-moz-range-thumb]:size-(--vis-range-thumb-size) [&::-moz-range-thumb]:appearance-none [&::-moz-range-thumb]:rounded-none [&::-moz-range-thumb]:border-0 [&::-moz-range-thumb]:bg-accent',
          vertical
            ? 'h-full [writing-mode:vertical-lr] [direction:rtl] [&::-webkit-slider-runnable-track]:w-(--vis-range-track-size) [&::-moz-range-track]:w-(--vis-range-track-size) [&::-webkit-slider-thumb]:-ml-(--layout-range-offset)'
            : '[&::-webkit-slider-runnable-track]:h-(--vis-range-track-size) [&::-moz-range-track]:h-(--vis-range-track-size) [&::-webkit-slider-thumb]:-mt-(--layout-range-offset)',
        )}
        {...props}
      />
    </span>
  );
}
