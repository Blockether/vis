import { useLayoutEffect, useRef } from 'react';

import type { FileSuggestion, SlashCommand } from '../lib/types';
import { commandLabel } from './CommandChip';
import { ItemOption } from '@/components/ui/item';

type FileSuggestions = {
  kind: 'files';
  items: readonly FileSuggestion[];
  selectedIndex: number;
  onSelect: (file: FileSuggestion) => void;
};

type SlashSuggestions = {
  kind: 'slashes';
  items: readonly SlashCommand[];
  selectedIndex: number;
  onSelect: (command: SlashCommand) => void;
};

export type ComposerSuggestionsProps = FileSuggestions | SlashSuggestions;

export function composerSuggestionListId(kind: ComposerSuggestionsProps['kind']): string {
  return kind === 'files' ? 'file-mention-list' : 'slash-command-list';
}

// This list is absolutely positioned inside the composer footer, so it is laid out against
// that footer's PADDING box and the footer's own gutters do not inset it. To stand exactly
// as wide as the input box it repeats those gutters at every breakpoint: safe areas, the
// 46rem reading column at `sm`, the 6xl container on a pointer device. Keeping only the `sm`
// rule left it narrower than a composer widened to `mouse:max-w-6xl`; dropping the gutters
// made it overhang the input. Its test pins the mirror against `SessionScreen`.
const FRAME =
  'absolute bottom-full left-[max(0.875rem,env(safe-area-inset-left))] right-[max(0.875rem,env(safe-area-inset-right))] mb-1.5 max-h-[min(20rem,55dvh)] overflow-y-auto rounded-none border border-dialog-edge bg-panel shadow-float transition-[opacity,transform,translate,scale,rotate] duration-150 starting:translate-y-2 starting:opacity-0 motion-reduce:transition-none sm:left-[max(1.5rem,env(safe-area-inset-left),calc((100%_-_46rem)/2))] sm:right-[max(1.5rem,env(safe-area-inset-right),calc((100%_-_46rem)/2))] mouse:left-[max(1.5rem,env(safe-area-inset-left),calc((100%_-_var(--container-6xl))/2_+_1.5rem))] mouse:right-[max(1.5rem,env(safe-area-inset-right),calc((100%_-_var(--container-6xl))/2_+_1.5rem))]';

/** Show `option` inside `list`, below its sticky `header`. Move no other scroller and keep the caret. */
function revealOption(list: HTMLElement, header: HTMLElement, option: HTMLElement) {
  const top = option.offsetTop - header.offsetHeight;
  const bottom = option.offsetTop + option.offsetHeight - list.clientHeight;
  if (top < list.scrollTop) list.scrollTop = top;
  else if (bottom > list.scrollTop) list.scrollTop = bottom;
}

/** The one completion list used by both `@file` and `/command`. */
export function ComposerSuggestions(props: ComposerSuggestionsProps) {
  const listRef = useRef<HTMLDivElement>(null);
  const headerRef = useRef<HTMLDivElement>(null);
  const selectedIndex = Math.min(props.selectedIndex, Math.max(0, props.items.length - 1));
  const files = props.kind === 'files';

  // The arrow keys move the selection; the list follows it.
  useLayoutEffect(() => {
    const list = listRef.current;
    const header = headerRef.current;
    const option = list?.querySelector<HTMLElement>('[role="option"][aria-selected="true"]');
    if (list && header && option) revealOption(list, header, option);
  }, [selectedIndex, props.items]);

  if (props.items.length === 0) return null;

  return (
    <div
      id={composerSuggestionListId(props.kind)}
      role="listbox"
      aria-label={files ? 'File mentions' : 'Slash commands'}
      className={FRAME}
      ref={listRef}
    >
      <div ref={headerRef} className="sticky top-0 z-10 bg-dialog-title px-3 py-2 font-mono text-meta font-bold text-dialog-title-foreground">
        {files ? 'Attach a file' : 'Slash commands'}
      </div>
      {files
        ? props.items.map((file, index) => (
            <ItemOption
              key={file.name}
              selected={index === selectedIndex}
              className="grid-cols-[1fr_auto] items-center"
              onClick={() => props.onSelect(file)}
            >
              <code
                className={`truncate font-mono text-ui font-semibold ${
                  index === selectedIndex ? 'text-accent-foreground' : 'text-accent-ink'
                }`}
              >
                {file.name}
              </code>
              <span
                className={`shrink-0 font-mono text-chip ${
                  index === selectedIndex ? 'text-accent-foreground' : 'text-dialog-hint'
                }`}
              >
                {[file.size, file.age, file.status !== 'clean' ? file.status : '']
                  .filter(Boolean)
                  .join(' · ')}
              </span>
            </ItemOption>
          ))
        : props.items.map((command, index) => (
            <ItemOption
              key={command.name}
              selected={index === selectedIndex}
              className="grid-cols-[7.5rem_1fr] items-start sm:grid-cols-[10rem_1fr]"
              onClick={() => props.onSelect(command)}
            >
              <code
                className={`break-words font-mono text-ui font-semibold ${
                  index === selectedIndex ? 'text-accent-foreground' : 'text-accent-ink'
                }`}
              >
                {commandLabel(command.name)}
              </code>
              <span
                className={`line-clamp-2 text-meta ${
                  index === selectedIndex ? 'text-accent-foreground' : 'text-dialog-hint'
                }`}
              >
                {command.doc}
              </span>
            </ItemOption>
          ))}
    </div>
  );
}
