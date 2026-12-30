import { keyed } from '../lib/keyed';
import type { ActivityContent } from '../lib/wire.generated';

type ShellBlock = Extract<ActivityContent[number], { type: 'shell' }>;

const SHELL_STAGE = /^(&&|\|\||\||;)\s*([\s\S]*)$/;
function ShellCommand({ command, prompt }: Pick<ShellBlock, 'command'> & { prompt: string }) {
  const stages = keyed(command, (stage) => stage).map(({ item: stage, key }, index) => {
    const match = index > 0 ? SHELL_STAGE.exec(stage) : null;
    return (
      <div
        key={key}
        data-shell-stage
        className={`whitespace-pre-wrap [overflow-wrap:anywhere] text-code-foreground ${index > 0 ? 'pl-(--layout-marker)' : ''}`}
      >
        {index === 0 ? (
          <>
            <span aria-hidden="true" className="text-dialog-hint">
              {prompt}{' '}
            </span>
            <span>{stage}</span>
          </>
        ) : match ? (
          <>
            <span className="text-code-syntax-keyword">{match[1]}</span> {match[2]}
          </>
        ) : (
          stage
        )}
      </div>
    );
  });
  if (!command.length) return null;
  return (
    <div>
      <div className="mb-(--layout-xs) emphasis-heading text-dialog-hint">Command</div>
      {stages}
    </div>
  );
}

/**
 * A command and what it printed. Each stage of the command is on its own line, with its
 * operator first. Standard error uses the error ink. With `tail`, show only the last
 * `tail` output lines, one row each, as a running step's live view.
 */
export function ShellView({ command, output, omitted_lines, tail, prompt = '$', outputLabel }: Omit<ShellBlock, 'type' | 'exit'> & {
  tail?: number;
  prompt?: string;
  outputLabel?: string;
}) {
  // The whole output wraps, so each part is one element. A cut line needs an element of its own.
  const parts =
    tail === undefined
      ? output
      : output
          .flatMap(({ stream, text }) => text.split('\n').map((line) => ({ stream, text: line })))
          .slice(-tail);
  const row = tail === undefined ? 'whitespace-pre-wrap break-words' : 'truncate whitespace-pre';
  return (
    <div
      data-shell-view
      role="group"
      aria-label="Shell"
      className="max-w-full overflow-x-auto overscroll-x-contain py-(--layout-hairline) face-app type-trace-caption rhythm-tab"
    >
      {tail === undefined && <ShellCommand command={command} prompt={prompt} />}
      {tail === undefined && command.length > 0 && (parts.length > 0 || Boolean(omitted_lines)) && (
        <div className="mb-(--layout-xs) mt-(--layout-sm) border-t border-edge-strong pt-(--layout-sm) emphasis-heading text-dialog-hint">Output</div>
      )}
      {tail === undefined && Boolean(omitted_lines) && (
        <div className="text-dialog-hint">… {omitted_lines} earlier lines</div>
      )}
      {parts.length > 0 && (
        <div aria-label={outputLabel}>
          {parts.map(({ stream, text }, index) => (
            <div
              key={index}
              data-shell-stream={stream}
              className={`${row} ${stream === 'stderr' ? 'text-code-error' : 'text-code-result'}`}
            >
              {/(^|\n)$/.test(text) ? `${text}\u00a0` : text}
            </div>
          ))}
        </div>
      )}
    </div>
  );
}
