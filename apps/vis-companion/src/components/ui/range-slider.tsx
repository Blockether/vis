import type { InputHTMLAttributes } from 'react';
import { cn } from '@/lib/utils';

/**
 * The range field's square track and thumb, with a finger-sized target. The input fills
 * its row, so the whole row takes a press; only the track paints the 4px line.
 */
export function RangeSlider({ className = '', ...props }: InputHTMLAttributes<HTMLInputElement>) {
  return (
    <span className={cn('flex min-h-11 min-w-0 items-center mouse:min-h-7', className)}>
      <input
        type="range"
        className="w-full min-w-0 cursor-pointer appearance-none self-stretch rounded-none bg-transparent accent-accent disabled:cursor-not-allowed [&::-webkit-slider-runnable-track]:h-1 [&::-webkit-slider-runnable-track]:bg-edge-strong [&::-webkit-slider-runnable-track]:[background-image:var(--range-gradient,none)] [&::-moz-range-track]:h-1 [&::-moz-range-track]:bg-edge-strong [&::-moz-range-track]:[background-image:var(--range-gradient,none)] [&::-webkit-slider-thumb]:-mt-(--layout-compact) [&::-webkit-slider-thumb]:size-4 [&::-webkit-slider-thumb]:appearance-none [&::-webkit-slider-thumb]:rounded-none [&::-webkit-slider-thumb]:border-0 [&::-webkit-slider-thumb]:bg-accent [&::-moz-range-thumb]:size-4 [&::-moz-range-thumb]:appearance-none [&::-moz-range-thumb]:rounded-none [&::-moz-range-thumb]:border-0 [&::-moz-range-thumb]:bg-accent"
        {...props}
      />
    </span>
  );
}
