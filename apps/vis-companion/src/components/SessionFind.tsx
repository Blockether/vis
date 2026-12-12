import type { useSessionFind } from '../lib/use-session-find';
import { ChevronIcon, CloseIcon } from './icons';
import { Button } from '@/components/ui/button';
import { Toggle } from '@/components/ui/toggle';

export function SessionFind({ find }: { find: ReturnType<typeof useSessionFind> }) {
  if (!find.isOpen) return null;
  const { input, query, change, move, total, status, turn, visible, close, matchCase, setMatchCase, regex, setRegex } = find;
  return (
      <search aria-label="Transcript search" data-find-turn-id={turn} data-find-visible={visible} className="relative z-10 flex min-h-10 shrink-0 items-center gap-1 border-b border-edge bg-panel px-2 py-1">
        <input
          ref={input}
          type="search"
          aria-label="Find in transcript"
          placeholder="Find in transcript"
          className="min-w-0 flex-1 border border-edge bg-page px-2 py-1 text-ui text-dialog-foreground"
          maxLength={256}
          value={query}
          onChange={(event) => change(event.target.value)}
          onKeyDown={(event) => {
            if (event.nativeEvent.isComposing || !['Enter', 'ArrowUp', 'ArrowDown'].includes(event.key)) return;
            event.preventDefault();
            event.stopPropagation();
            move(event.shiftKey || event.key === 'ArrowUp' ? -1 : 1);
          }}
        />
        <Toggle aria-label="Match case" title="Match case" pressed={matchCase} onPressedChange={setMatchCase}>Aa</Toggle>
        <Toggle aria-label="Use regular expression" title="Use regular expression" pressed={regex} onPressedChange={setRegex}>.*</Toggle>
        <output aria-live="polite" className="whitespace-nowrap px-1 text-meta tabular-nums text-dialog-hint">{status}</output>
        <Button size="icon" variant="ghost" aria-label="Previous match" disabled={!total} onClick={() => move(-1)}><ChevronIcon className="size-3.5 -rotate-90" /></Button>
        <Button size="icon" variant="ghost" aria-label="Next match" disabled={!total} onClick={() => move(1)}><ChevronIcon className="size-3.5 rotate-90" /></Button>
        <Button size="icon" variant="ghost" aria-label="Close transcript search" onClick={close}><CloseIcon className="size-3.5" /></Button>
      </search>
  );
}
