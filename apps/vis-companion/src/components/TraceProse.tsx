import type { ReactNode } from 'react';
import { JustifiedProse } from './JustifiedProse';

export function TraceProse({ as, children, className }: { as?: 'p' | 'span'; children: ReactNode; className: string }) {
  return (
    <JustifiedProse as={as} className={`m-0 text-justify type-trace-detail [overflow-wrap:anywhere] ${className}`}>
      {children}
    </JustifiedProse>
  );
}
