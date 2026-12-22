import type { ReactNode } from 'react';
import { JustifiedProse } from './JustifiedProse';

export function TraceProse({ children, className }: { children: ReactNode; className: string }) {
  return (
    <JustifiedProse className={`m-0 text-justify type-trace-detail [overflow-wrap:anywhere] ${className}`}>
      {children}
    </JustifiedProse>
  );
}
