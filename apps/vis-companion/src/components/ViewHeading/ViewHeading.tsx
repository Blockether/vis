import { type ReactNode } from 'react';

/** Shared section typography; callers keep plain text or inline Markdown semantics. */
export function ViewHeading({
  level = 3,
  children,
}: {
  level?: 1 | 2 | 3 | 4 | 5 | 6;
  children: ReactNode;
}) {
  const Heading = `h${level}` as 'h1' | 'h2' | 'h3' | 'h4' | 'h5' | 'h6';
  return (
    <Heading
      className={`face-app emphasis-strong text-white ${level === 1 ? 'type-head' : level === 2 ? 'type-subhead' : 'type-title'}`}
    >
      {children}
    </Heading>
  );
}
