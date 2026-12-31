import { useEffect } from 'react';
import { storyStep } from '@/test-data/steps';
import { STORY_LIVE_VIEW } from '@/test-data/gateway-data';
import type { Task } from '@/lib/wire.generated';
import task from '../../../../../contract/fixtures/task.json';
import { renderSessionScreen, sessionFixture, subscriptionHub } from './session-screen-harness';
import type { TurnQueuedPayload } from '@/lib/wire.generated';
import type { QueuedTurn } from '@/lib/types';
import { live as liveTeam } from '@/test-data/team';
import { voiceCapabilities } from '@/test-live-voice';
import { claimLiveVoice } from '@/lib/live-voice-owner';
import type { LiveVoiceSession } from '@/lib/live-voice';
import type { VoiceModel } from '@/lib/wire.generated';

/** The transcription model of a machine, in one state of the footer. */
const listening: Record<string, VoiceModel> = {
  'download-both': { status: 'downloading', engine: 'gigaam-local', progress: 10 },
  'download-failed': { status: 'failed', engine: 'gigaam-local', error: 'The disk is full.' },
};
const machine = (model: VoiceModel) => ({
  version: 1, features: { voice: { enabled: true, model }, attachments: { max_files: 8, media_types: ['image/*'] } },
});

function mountFooter(state: string) {
  const sidebar = state === 'sidebar';
  const isVoice = state.startsWith('voice');
  const team = !sidebar && state !== 'running' && !isVoice && !listening[state] && state !== 'queued';
  const agents = team ? liveTeam : [];
  const started = agents[0]?.created_at ?? Date.now() - 72_000;
  const session = sessionFixture({
    id: 'leader', title: 'Review the vote routes', status: 'running', live: true,
    current_turn_id: 'turn-2', running_started_at: started, running_created_at: started,
    running_position: 1, running_request: 'Separate the vote tables and check the migration.',
  });
  const events = subscriptionHub();
  const model = { provider: 'openai-codex', model: 'gpt-6-astra' };
  const tasks: Task[] = [{ ...task, session_id: session.id, kind: 'tool', state: 'running', started_at: started }];
  let seq = 0;
  const messages = ['Check the mobile layout too.', 'Test the migration rollback.', 'Summarize the changes.'];
  let turns: QueuedTurn[] = sidebar || isVoice || state === 'running' || (listening[state] && state !== 'download-both') || state === 'team' ? [] :
    messages.map((request, i) => ({ turnId: `next-${i}`, request, preview: request, attachments: [] }));
  const mark = (id: string, deliver: TurnQueuedPayload['deliver']) => {
    turns = turns.map(row => row.turnId === id ? { ...row, deliver } : row);
    const row = turns.find(item => item.turnId === id);
    if (row) events.emit({ type: 'turn.queued.updated', seq: ++seq, turn_id: id,
      request: row.request, request_preview: row.preview, deliver });
  };
  return renderSessionScreen({
    session, attachSteps: [storyStep({ id: 'turn-2:1', status: 'running' })],
    subscriptions: {
      tasks: () => sidebar ? tasks : undefined,
      ...(!sidebar && { subscribeSession: events.subscribeSession }),
      subscribeConnection: (notify: (connected: boolean) => void) => {
        notify(true);
        return () => {};
      },
    },
    client: {
      ...(isVoice && { base: 'https://live.example.com' }),
      ...(listening[state] && {
        cachedCapabilities: () => machine(listening[state]),
        capabilities: async () => machine(listening[state]),
        voiceModel: async () => listening[state],
        liveVoiceCapabilities: async () => {
          const caps = voiceCapabilities();
          caps.engines.tts.available = false;
          return caps;
        },
        speechModel: async () => ({ status: 'downloading', engine: 'pokka-local', progress: 42 }),
      }),
      cachedSessionModel: () => model,
      sessionModel: async () => model,
      liveViews: async () => sidebar ? [{ ...STORY_LIVE_VIEW, placement: 'panel' }] : [],
      suggestFiles: async () => [
        { name: 'src/', size: '', status: 'clean', age: '1d' },
        { name: 'routes.ts', size: '1KB', status: 'modified', age: '2m' },
      ],
      cachedAgents: () => agents,
      cachedQueuedTurns: () => turns,
      queuedTurns: async () => ({ turns, paused: null }),
      deleteQueuedTurn: async (_sid: string, id: string) => {
        turns = turns.filter(row => row.turnId !== id);
        events.emit({ type: 'turn.queued.deleted', seq: ++seq, turn_id: id, reason: 'cancelled' });
      },
      markQueuedTurn: async (_sid: string, id: string, deliver: TurnQueuedPayload['deliver']) => mark(id, deliver),
      sendQueueNow: async () => turns.forEach(row => mark(row.turnId, 'next_iteration')),
      moveQueuedTurn: async (_sid: string, id: string, position: number, deliver?: TurnQueuedPayload['deliver']) => {
        if (deliver) mark(id, deliver);
        const row = turns.find(item => item.turnId === id);
        if (!row) return;
        turns = turns.filter(item => item !== row);
        turns.splice(position - 1, 0, row);
        events.emit({ type: 'turn.queued.moved', seq: ++seq, turn_id: id, queue: turns.map(item => item.turnId) });
      },
      editQueuedTurn: async (_sid: string, id: string, _token: string, action: string,
        draft?: { request: string; displayRequest: string }) => {
        if (action === 'save' && draft) {
          turns = turns.map(row => row.turnId === id
            ? { ...row, request: draft.request, preview: draft.displayRequest } : row);
        }
        return turns.find(row => row.turnId === id);
      },
    },
  });
}

/** Start hands-free voice, wait for its download and write a draft meanwhile. */
async function showVoiceDownload(container: HTMLElement) {
  const { fireEvent, waitFor, within } = await import('@testing-library/react');
  const start = await within(container).findByRole('button', { name: 'Start hands-free voice' });
  const editor = container.querySelector<HTMLElement & { value: string }>('[role=textbox]')!;
  // The draft of an earlier state would refuse the start.
  fireEvent.change(editor, { target: { value: '' } });
  fireEvent.click(start);
  await waitFor(() => { if (!container.querySelector('[data-status-line=download-voice]')) throw new Error('No download'); });
  fireEvent.change(editor, { target: { value: 'I can still write while it downloads.' } });
}

/** Press the microphone of a machine whose model failed. The page has no microphone, so close that notice. */
async function showVoiceFailure(container: HTMLElement) {
  const { fireEvent, within } = await import('@testing-library/react');
  fireEvent.click(await within(container).findByRole('button', { name: 'Dictate message' }));
  const isMicrophoneNotice = (button: HTMLElement) => button.closest('[data-status-line]')?.getAttribute('data-status-line') === 'composer-notice';
  const dismiss = await within(container).findAllByRole('button', { name: 'Dismiss notice' }, { timeout: 5000 });
  dismiss.filter(isMicrophoneNotice).forEach((button) => fireEvent.click(button));
}

/** Hands-free voice without a microphone: Vis hears the user, or speaks. */
function showVoice(state: 'voice' | 'voice-speaking') {
  const isSpeaking = state === 'voice-speaking';
  const session: Pick<LiveVoiceSession, 'stop' | 'setMuted' | 'setOutputMuted' | 'interrupt'> = {
    stop: async () => {}, setMuted: () => {}, setOutputMuted: () => {}, interrupt: () => {},
  };
  claimLiveVoice({
    base: 'https://live.example.com', sid: 'leader', title: 'Review the vote routes', session: session as LiveVoiceSession,
    view: {
      phase: 'live', muted: false, outputMuted: false, speaks: true, final: false, turnId: null, message: null, reconciled: false, receipts: [],
      transcript: isSpeaking ? '' : 'Check the mobile layout as well',
      state: {
        voice_session_id: 'v', capture_generation: 1, output_epoch: 1, capture: 'live',
        utterance: 'idle', agent: 'idle', output: isSpeaking ? 'playing' : 'idle',
      },
    },
  });
}

// Let SessionScreen own the layout, subscriptions and interactions. Only the data is local.
export function SessionFooterPage({ state, ready }: { state: string; ready: () => void }) {
  useEffect(() => {
    let frame = requestAnimationFrame(() => {
      const view = mountFooter(state);
      view.container.className = 'fixed inset-0 flex flex-col bg-ink text-white';
      const footer = view.container.querySelector('footer')!;
      if (state === 'expanded') footer.querySelector<HTMLButtonElement>('[data-agent-dock] button[aria-expanded="false"]')?.click();
      if (state === 'download-both') void showVoiceDownload(view.container).then(ready);
      else if (state === 'download-failed') void showVoiceFailure(view.container).then(ready);
      else {
        if (state === 'voice' || state === 'voice-speaking') showVoice(state);
        frame = requestAnimationFrame(ready);
      }
    });
    return () => cancelAnimationFrame(frame);
  }, [ready, state]);
  return null;
}
