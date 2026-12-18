import { useLayoutEffect, useRef } from 'react';

import type { FileSuggestion, SlashCommand } from '../lib/types';
import { CommandChip } from './CommandChip';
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

// The list stands inside the composer card and joins its top edge: as wide as the card,
// no gap, the card's top corners carried up to the list.
const FRAME =
  'absolute -inset-x-px bottom-full z-10 max-h-[min(20rem,55dvh)] overflow-y-auto rounded-t-2xl border border-b-0 border-edge bg-panel transition-[opacity,transform,translate,scale,rotate] duration-150 starting:translate-y-2 starting:opacity-0 motion-reduce:transition-none';

/** Show `option` inside `list`, below its sticky `header`. Move no other scroller and keep the caret. */
function revealOption(list: HTMLElement, header: HTMLElement | null, option: HTMLElement) {
  const top = option.offsetTop - (header?.offsetHeight ?? 0);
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
    if (list && option) revealOption(list, header, option);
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
      {files && (
        <div ref={headerRef} className="sticky top-0 z-10 bg-panel px-3 pt-2 pb-1 font-mono text-meta font-bold uppercase text-dialog-foreground">
          Attach a file
        </div>
      )}
      {files
        ? props.items.map((file, index) => (
            <ItemOption
              key={file.name}
              selected={index === selectedIndex}
              className="grid-cols-[1fr_auto] items-center"
              onClick={() => props.onSelect(file)}
            >
              <code
                className={`truncate font-mono text-meta font-semibold ${
                  index === selectedIndex ? 'text-accent-foreground' : 'text-accent-ink'
                }`}
              >
                {file.name}
              </code>
              <span
                className={`shrink-0 font-mono text-meta ${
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
              <CommandChip command={command} suggestion />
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
