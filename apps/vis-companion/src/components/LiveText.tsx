import { useRef, type HTMLAttributes, type Ref } from 'react';
import { useLiveText, type LiveTextOptions } from '../lib/use-live-text';

type LiveTextProps = HTMLAttributes<HTMLElement> & LiveTextOptions & {
  as?: 'div' | 'section' | 'span';
};

/** An element whose text is written in while the reader watches. */
export function LiveText({ as: Tag = 'div', live, enters, rewrites, ...props }: LiveTextProps) {
  const root = useRef<HTMLElement>(null);
  useLiveText(root, { live, enters, rewrites });
  return <Tag {...props} ref={root as Ref<never>} />;
}
