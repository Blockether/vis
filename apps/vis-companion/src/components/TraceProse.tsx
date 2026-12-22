import type { ReactNode } from 'react';
import { JustifiedProse } from './JustifiedProse';

export const traceRowSpacing = 'items-center gap-x-(--layout-gap) py-(--layout-compact)';

export function TraceProse({ children, className }: { children: ReactNode; className: string }) {
  return (
    <JustifiedProse className={`m-0 text-justify type-trace-detail [overflow-wrap:anywhere] ${className}`}>
      {children}
    </JustifiedProse>
  );
}
