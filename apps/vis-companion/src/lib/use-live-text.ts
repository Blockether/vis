import { useLayoutEffect, useRef, type RefObject } from 'react';
import { TextReveal, canRevealText } from './text-reveal';

export type LiveTextOptions = {
  /** The text can still grow. */
  live: boolean;
  /** The text is new to the reader. A restored text shows at once. */
  enters?: boolean;
  /** A label that changes in place, not a text that grows. */
  rewrites?: boolean;
};

/** Writes in the text of `root` while the reader watches (see lib/text-reveal). */
export function useLiveText(
  root: RefObject<HTMLElement | null>,
  { live, enters = false, rewrites = false }: LiveTextOptions,
): void {
  const reveal = useRef<TextReveal | null>(null);

  // The element can mount after its component, so look at each commit.
  useLayoutEffect(() => {
    if (reveal.current) {
      if (!live) reveal.current.complete();
    } else if (root.current && canRevealText()) {
      reveal.current = new TextReveal(root.current, { enters, rewrites, live });
    }
  });

  useLayoutEffect(() => () => {
    reveal.current?.stop();
    reveal.current = null;
  }, []);
}
