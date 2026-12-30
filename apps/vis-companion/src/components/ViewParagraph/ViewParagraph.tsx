import { type ReactNode } from 'react';
import { PROSE } from '@/components/Text/Text';

/** Readable view prose; use a div when the caller supplies block Markdown. */
export function ViewParagraph({
  as: Tag = 'p',
  children,
}: {
  as?: 'p' | 'div';
  children: ReactNode;
}) {
  return <Tag className={`face-app type-copy text-white ${PROSE}`}>{children}</Tag>;
}
