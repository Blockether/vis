import { rootRelativePath } from '../../lib/path';
import type { HeldStep } from '../../lib/types';
import type { RunningTurn } from './live-turn';

function compactLabel(value: string, fallback: string): string {
  const label = value.split('\n', 1)[0].trim();
  if (!label) return fallback;
  return label.length > 64 ? `${label.slice(0, 61)}…` : label;
}

function commandPhase(request: string, agentName: string): string | null {
  const text = request.trim();
  if (text.startsWith('!&')) {
    return `${agentName} is starting: ${compactLabel(text.slice(2), '…')}`;
  }
  if (text.startsWith('!')) {
    return `${agentName} is running: ${compactLabel(text.slice(1), '…')}`;
  }
  if (text.startsWith('/')) {
    return `${agentName} is running: ${compactLabel(text.split(/\s+/, 1)[0], 'command')}`;
  }
  return null;
}

/** The model step of the running turn; 0 before the first one. */
export function runningTurnIteration(turn: RunningTurn, steps: readonly HeldStep[]): number {
  return Math.max(steps.at(-1)?.position ?? 0, turn.progress?.iteration ?? 0);
}

export function runningTurnPhase(
  turn: RunningTurn,
  steps: readonly HeldStep[],
  connected: boolean,
  sessionRoots: readonly (string | null | undefined)[],
  watching: string | null,
  agentName: string,
): string {
  if (!connected) return 'Reconnecting — checking turn status';
  if (turn.cancelling) return `${agentName} is cancelling`;

  const last = steps.at(-1);
  const progress = turn.progress;
  const iteration = runningTurnIteration(turn, steps);

  const wait = progress?.extensionWait;
  if (wait?.stage === 'waiting') return 'Waiting for extensions';
  if (wait?.stage === 'preparing') {
    return wait.package
      ? `Preparing extensions ${compactLabel(wait.package, '…')}`
      : 'Preparing extensions';
  }
  if (!progress && last?.error != null) return `${agentName} is retrying`;
  if (turn.resumed) return `${agentName} is continuing after a gateway restart`;
  // Nothing has arrived from the engine yet. The message IS sent — that is the
  // one thing this screen knows for certain — and the clock beside this line
  // says how long ago. `${agentName} is waiting for an update` put the waiting on Vis
  // while the request was still in flight, and read as a hang from the first
  // second (measured: no turn on this machine reaches its first token in under
  // one second; the median is 6.4s).
  // The gateway has no turn until every attachment is uploaded; a phone recording
  // can take minutes, and "sent your message" read as a hang for all of them.
  if (turn.upload && !turn.id) {
    const recording = turn.attachments?.some((file) => file.media_type.startsWith('audio/'));
    return `Sending ${recording ? 'the recording' : 'attachments'} · ${turn.upload.percent}%`;
  }
  if (iteration === 0) {
    if (turn.requestKind === 'council') return `${agentName} received a Council message`;
    return commandPhase(turn.request, agentName) ?? `${agentName} sent your message`;
  }

  // A run SHOWING its work is not thinking: the panel under this row is live and
  // yours to stop. `${agentName} is thinking... 10m 1s` over an open CI run read
  // as a hang for as long as the run took, with the answer already on screen.
  if (watching)
    return `${agentName} is showing ${compactLabel(watching, 'a live view')} — live`;
  switch (progress?.kind) {
    case 'bash-run':
      return `${agentName} is running: ${compactLabel(progress.command ?? '', '…')}`;
    case 'bash-bg':
      return `${agentName} is starting: ${compactLabel(progress.command ?? '', '…')}`;
    case 'slash':
      return `${agentName} is running: ${compactLabel(progress.command ?? '', 'command')}`;
    case 'attachment-transcription': {
      const wait = progress.transcription;
      const which =
        wait && wait.recordings > 1 ? `recording ${wait.recording} of ${wait.recordings}` : 'the recording';
      return `${agentName} is transcribing ${which}${wait?.percent == null ? '' : ` · ${wait.percent}%`}`;
    }
    case 'running-block':
      return `${agentName} is running ${progress.displayLanguage ? `${progress.displayLanguage} ` : ''}code`;
    case 'provider-wait':
      // The model is silent. The line under this one says for how long and what comes next.
      return `${agentName} is waiting for ${progress.model ?? 'the provider'}`;
    case 'provider-call':
      if (progress.phrase) return progress.phrase.replace(/[.…。]+$/u, '');
      // Naming the model is what makes this line change during the longest
      // silence of the turn: "sent" -> "calling claude-opus-5" -> "thinking".
      return `${agentName} is calling ${progress.model ?? 'the provider'}`;
    case 'provider-retry':
      return `${agentName} is retrying`;
    case 'response-parse':
      return `${agentName} is parsing the model response`;
    case 'code':
      return `${agentName} is running code`;
    case 'tool':
    case 'tool-call': {
      if (progress.phrase) return `${agentName} is ${progress.phrase}`;
      const label = rootRelativePath(progress.label, sessionRoots);
      return `${agentName} is running: ${progress.operation || 'tool'}${label ? ` ${compactLabel(label, '')}` : ''}`;
    }
    default:
      break;
  }

  // Steps are historical content, not evidence of the current phase.
  return `${agentName} is working`;
}
