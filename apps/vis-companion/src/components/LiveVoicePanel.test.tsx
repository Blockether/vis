// @vitest-environment jsdom
import { act, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { LiveVoicePanel, LiveVoicePanelContent } from './LiveVoicePanel';
import type { LiveVoiceGateway } from '../lib/live-voice';
import type { SpeechModelSource } from './LiveVoiceSpeech';
import { currentLiveVoice } from '../lib/live-voice-owner';
import { LIVE_VOICE_LIMITS } from '../lib/live-voice-protocol';
import type { VoiceLiveCapabilities, VoiceState } from '../lib/wire.generated';
import { voiceCapabilities } from '../test-live-voice';

const media = vi.hoisted(() => ({
  reason: null as string | null,
  mobile: false,
  platform: 'web',
  factory: vi.fn(),
  close: vi.fn(),
  capture: vi.fn(),
}));
vi.mock('@capacitor/core', () => ({ Capacitor: { getPlatform: () => media.platform } }));
vi.mock('../lib/live-voice-audio', () => ({
  liveVoiceDeviceReason: () => media.reason,
  liveVoiceNeedsVerification: () => media.mobile,
  createLiveVoiceAudio: (allowed: boolean) => {
    media.factory(allowed);
    return {
      prepare: async () => undefined,
      capture: media.capture,
      stopCapture: vi.fn(),
      play: vi.fn(),
      stopOutput: vi.fn(),
      close: media.close,
    };
  },
}));
const state: VoiceState = {
  voice_session_id: 'v',
  capture_generation: 1,
  output_epoch: 1,
  capture: 'live',
  utterance: 'idle',
  agent: 'idle',
  output: 'idle',
};
class Socket {
  static last: Socket;
  readyState = 1;
  bufferedAmount = 0;
  binaryType = '';
  onmessage: ((event: { data: string }) => void) | null = null;
  onerror = null;
  onclose = null;
  onopen = null;
  send = vi.fn();
  close = vi.fn();
  constructor() {
    Socket.last = this;
  }
}
let gateways = 0;
// Each test has its own gateway, so the closed voice of one test never shows in the next.
function gateway(enabled = true): LiveVoiceGateway & SpeechModelSource & { base: string } {
  return {
    base: `https://gateway-${++gateways}.example.com`,
    liveVoiceCapabilities: vi.fn(async () => voiceCapabilities({ enabled, available: enabled })),
    startLiveVoice: vi.fn(async () => ({
      voice_session_id: 'v',
      client_id: 'c',
      media_path: '/media',
      ticket: 'ticket',
      state,
      limits: LIVE_VOICE_LIMITS,
      capabilities: voiceCapabilities(),
    })),
    liveVoiceSnapshot: vi.fn(async () => ({ state, receipts: [] })),
    endLiveVoice: vi.fn(async () => undefined),
    liveVoiceMediaUrl: () => 'wss://gateway.example.com/media',
    speechModel: vi.fn(async () => ({ status: 'ready' as const, engine: 'pokka-local' })),
  };
}
beforeEach(() => {
  media.reason = null;
  media.mobile = false;
  media.platform = 'web';
  media.factory.mockReset();
  media.close.mockReset();
  media.capture.mockReset().mockResolvedValue(undefined);
  vi.stubGlobal('WebSocket', Socket);
});
afterEach(async () => {
  await currentLiveVoice()?.session.stop();
  vi.unstubAllGlobals();
});

describe('hands-free panel', () => {
  // User report: hands-free voice asked to confirm before it started.
  it('connects on the request without a second press', async () => {
    const client = gateway();
    render(<LiveVoicePanel title="Chat" client={client} sid="s" startRequest={1} disabled={false} onActive={vi.fn()} onBegin={vi.fn()} />);
    expect(screen.queryByText(/Start hands-free voice/)).toBeNull();
    expect(screen.queryByRole('button', { name: 'Start voice' })).toBeNull();
    await waitFor(() => expect(client.startLiveVoice).toHaveBeenCalledOnce());
  });
  it('keeps a pending start when the parent replaces its activity callback', async () => {
    const client = gateway();
    const props = { client, title: 'Chat', sid: 's', disabled: false, startRequest: 1, onBegin: vi.fn() };
    const previous = vi.fn();
    const view = render(<LiveVoicePanel {...props} onActive={previous} />);
    view.rerender(<LiveVoicePanel {...props} onActive={vi.fn()} />);
    expect(previous).not.toHaveBeenCalledWith(false);
    await waitFor(() => expect(client.startLiveVoice).toHaveBeenCalledOnce());
    fireEvent.click(screen.getByRole('button', { name: 'End voice mode' }));
    await waitFor(() => expect(client.endLiveVoice).toHaveBeenCalledOnce());
  });
  it('keeps one live session when its controls move to an artifact overlay', async () => {
    const target = document.createElement('div');
    document.body.append(target);
    const client = gateway();
    const props = {
      client, sid: 's', disabled: false, startRequest: 1,
      onActive: vi.fn(), onBegin: vi.fn(),
    };
    const rendered = render(<LiveVoicePanel title="Chat" {...props} />);
    try {
      await waitFor(() => expect(client.startLiveVoice).toHaveBeenCalledTimes(1));
      rendered.rerender(<LiveVoicePanel title="Chat" {...props} controlsTarget={target} />);
      expect(within(target).getByRole('button', { name: 'End voice mode' })).toBeVisible();
      expect(client.endLiveVoice).not.toHaveBeenCalled();
      expect(media.close).not.toHaveBeenCalled();
      rendered.rerender(<LiveVoicePanel title="Chat" {...props} controlsTarget={null} />);
      expect(target).toBeEmptyDOMElement();
      expect(client.startLiveVoice).toHaveBeenCalledTimes(1);
      fireEvent.click(screen.getByRole('button', { name: 'End voice mode' }));
      await waitFor(() => expect(client.endLiveVoice).toHaveBeenCalledTimes(1));
    } finally {
      rendered.unmount();
      target.remove();
    }
  });

  it.each([
    ['running', 'playing', false, 'Speaking', 'Task running', 'Speaking'],
    [
      'waiting_for_input',
      'playing',
      false,
      'Waiting for you',
      'Use the session input controls.',
      'Speaking',
    ],
    ['queued', 'synthesizing', true, 'Microphone muted', 'Task queued', 'Preparing speech'],
    ['cancelling', 'muted', false, 'Listening', 'Cancellation requested', 'Speech muted'],
  ] as const)(
    'shows %s and %s independently of capture',
    (agent, output, muted, headline, taskLabel, outputLabel) => {
      const action = vi.fn();
      render(
        <LiveVoicePanelContent
          disabled={false}
          reason={null}
          view={{
            phase: 'live',
            muted,
            outputMuted: false,
            speaks: true,
            transcript: '',
            final: false,
            state: { ...state, agent, output },
            turnId: null,
            message: 'Choose a task with the task controls.',
            reconciled: false,
            receipts: [],
          }}
          onStart={action}
          onMute={action}
          onOutputMute={action}
          onStopSpeech={action}
          onCancelTask={action}
          onEnd={action}
        />,
      );
      const ink = headline === 'Speaking' ? 'text-warn' : muted ? 'text-muted' : headline === 'Listening' ? 'text-ok-ink' : 'text-accent-ink';
      expect(screen.getByText(headline)).toHaveClass(ink);
      // One headline: the state that the person must know first.
      for (const other of ['Speaking', 'Waiting for you', 'Microphone muted', 'Listening']) {
        expect(screen.queryAllByText(other, { selector: 'p' })).toHaveLength(other === headline ? 1 : 0);
      }
      expect(screen.queryByRole('button', { name: 'Stop speech' }) !== null).toBe(output !== 'muted');
      expect(screen.getByText(taskLabel)).toBeInTheDocument();
      expect(screen.getByText(outputLabel)).toBeInTheDocument();
      expect(screen.getByText('Choose a task with the task controls.')).toBeInTheDocument();
      expect(action).not.toHaveBeenCalled();
    },
  );
  it('offers no speech switch when the gateway cannot speak', () => {
    const action = vi.fn();
    render(
      <LiveVoicePanelContent
        disabled={false}
        reason={null}
        view={{
          phase: 'live', muted: false, outputMuted: true, speaks: false, transcript: '', final: false,
          state: { ...state, output: 'muted' }, turnId: null, message: null, reconciled: false, receipts: [],
        }}
        onStart={action} onMute={action} onOutputMute={action} onStopSpeech={action} onCancelTask={action} onEnd={action}
      />,
    );
    expect(screen.getByText('Answers in text')).toBeVisible();
    fireEvent.click(screen.getByRole('button', { name: 'More voice controls' }));
    expect(screen.getByText('Cancel voice task')).toBeInTheDocument();
    expect(screen.queryByText(/mute speech/i)).toBeNull();
  });
  /** A live voice on a gateway without a speech model. Its controls are in the toolbar, as on a desktop. */
  async function mute(client: ReturnType<typeof gateway>) {
    const caps = voiceCapabilities();
    caps.engines.tts.available = false;
    const opened = await client.startLiveVoice('s', 'c', false);
    vi.mocked(client.startLiveVoice).mockClear().mockResolvedValueOnce({ ...opened, capabilities: caps });
    const toolbar = document.body.appendChild(document.createElement('div'));
    const view = render(<LiveVoicePanel title="Chat" client={client} sid="s" startRequest={1} toolbar={toolbar} disabled={false} onActive={vi.fn()} onBegin={vi.fn()} />);
    await waitFor(() => expect(client.startLiveVoice).toHaveBeenCalledOnce());
    await send({ type: 'session.ready', state: { ...state, output: 'muted' }, capabilities: {}, limits: {} });
    return () => { view.unmount(); toolbar.remove(); };
  }
  const send = (event: object) => act(async () => { Socket.last.onmessage?.({ data: JSON.stringify(event) }); });
  // User report: hands-free voice answered in text only, and nothing on the screen said why.
  it('offers the missing speech model and speaks after the download, between two requests', async () => {
    const client = gateway();
    vi.mocked(client.speechModel).mockImplementation(async ({ start } = {}) => ({ status: start ? 'downloading' : 'absent', engine: 'pokka-local', progress: 40 }));
    const leave = await mute(client);
    expect(await screen.findByText('Vis cannot speak yet. The voice model is not on this gateway.')).toBeVisible();
    await send({ type: 'session.state', state: { ...state, output: 'muted', agent: 'running', running_turn_id: 't' } });
    fireEvent.click(await screen.findByRole('button', { name: 'Download voice' }));
    expect(await screen.findByText('Downloading the voice, 40%. Answers stay in text until then.')).toBeVisible();
    expect(client.speechModel).toHaveBeenCalledWith({ start: true, engine: 'pokka-local' });
    vi.mocked(client.speechModel).mockResolvedValue({ status: 'ready', engine: 'pokka-local' });
    expect(await screen.findByText('The voice is ready. Vis speaks after this request.', {}, { timeout: 3000 })).toBeVisible();
    expect(client.startLiveVoice).toHaveBeenCalledOnce();
    await send({ type: 'session.state', state: { ...state, output: 'muted', agent: 'terminal' } });
    await waitFor(() => expect(client.startLiveVoice).toHaveBeenCalledTimes(2));
    leave();
  });
  it('does not restart in a loop when the model is ready but the voice stays silent', async () => {
    const client = gateway();
    const leave = await mute(client);
    fireEvent.click(await screen.findByRole('button', { name: 'Turn on speech' }));
    await waitFor(() => expect(client.startLiveVoice).toHaveBeenCalledTimes(2));
    leave();
  });
  it('says why a download failed and offers it again', async () => {
    const client = gateway();
    vi.mocked(client.speechModel).mockResolvedValue({ status: 'failed', engine: 'pokka-local', error: 'The disk is full.' });
    const leave = await mute(client);
    expect(await screen.findByText('The voice did not download. The disk is full.')).toBeVisible();
    expect(screen.getByRole('button', { name: 'Try again' })).toBeEnabled();
    leave();
  });
  it('stays hidden and does not request media before a microphone action', async () => {
    const client = gateway();
    const { container } = render(<LiveVoicePanel title="Chat" client={client} sid="s" disabled={false} onActive={vi.fn()} onBegin={vi.fn()} />);
    expect(container).toBeEmptyDOMElement();
    expect(client.liveVoiceCapabilities).not.toHaveBeenCalled();
    expect(media.factory).not.toHaveBeenCalled();
  });
  // User report: a voice failure looked like plain text on the page background.
  it('shows a failure on the error surface and a connection on the page', async () => {
    const client = gateway(false);
    render(<LiveVoicePanel title="Chat" client={client} sid="s" startRequest={1} disabled={false} onActive={vi.fn()} onBegin={vi.fn()} />);
    expect(screen.getByRole('region', { name: 'Hands-free voice' })).not.toHaveClass('bg-err-surface');
    await screen.findByText('Voice stopped');
    expect(screen.getByRole('region', { name: 'Hands-free voice' })).toHaveClass('bg-err-surface', 'border-err-edge');
  });
  it('reports an unavailable gateway after an explicit request and allows retry', async () => {
    const client = gateway(false);
    render(<LiveVoicePanel title="Chat" client={client} sid="s" startRequest={1} disabled={false} onActive={vi.fn()} onBegin={vi.fn()} />);
    expect(await screen.findByText('Hands-free voice is unavailable on this gateway.')).toBeInTheDocument();
    expect(client.startLiveVoice).not.toHaveBeenCalled();
    fireEvent.click(screen.getByRole('button', { name: 'Retry voice' }));
    await waitFor(() => expect(client.liveVoiceCapabilities).toHaveBeenCalledTimes(2));
  });
  it('starts iOS without a testing checkbox and keeps native audio enabled', async () => {
    media.mobile = true;
    media.platform = 'ios';
    const client = gateway();
    render(<LiveVoicePanel title="Chat" client={client} sid="s" startRequest={1} disabled={false} onActive={vi.fn()} onBegin={vi.fn()} />);
    await waitFor(() => expect(client.startLiveVoice).toHaveBeenCalledTimes(1));
    expect(media.factory).toHaveBeenCalledWith(true);
    expect(screen.queryByRole('checkbox')).not.toBeInTheDocument();
    expect(screen.queryByText(/pilot|Mobile test|requests admitted/)).not.toBeInTheDocument();
    fireEvent.click(screen.getByRole('button', { name: 'End voice mode' }));
    await waitFor(() => expect(client.endLiveVoice).toHaveBeenCalled());
    await waitFor(() => expect(screen.queryByRole('region', { name: 'Hands-free voice' })).not.toBeInTheDocument());
  });
  it('retains Android verification after the microphone action', async () => {
    media.mobile = true;
    media.platform = 'android';
    const client = gateway();
    render(<LiveVoicePanel title="Chat" client={client} sid="s" startRequest={1} disabled={false} onActive={vi.fn()} onBegin={vi.fn()} />);
    expect(await screen.findByRole('button', { name: 'Start voice' })).toBeDisabled();
    fireEvent.click(screen.getByRole('checkbox', { name: 'Enable mobile audio testing' }));
    fireEvent.click(screen.getByRole('button', { name: 'Start voice' }));
    await waitFor(() => expect(client.startLiveVoice).toHaveBeenCalledTimes(1));
  });
  it('asks for Android verification again when voice starts after End', async () => {
    media.mobile = true;
    media.platform = 'android';
    const client = gateway();
    const props = { client, sid: 's', disabled: false, onActive: vi.fn(), onBegin: vi.fn() };
    const rendered = render(<LiveVoicePanel title="Chat" {...props} startRequest={1} />);
    fireEvent.click(await screen.findByRole('checkbox', { name: 'Enable mobile audio testing' }));
    fireEvent.click(screen.getByRole('button', { name: 'Start voice' }));
    await waitFor(() => expect(client.startLiveVoice).toHaveBeenCalledTimes(1));
    fireEvent.click(screen.getByRole('button', { name: 'End voice mode' }));
    await waitFor(() => expect(screen.queryByRole('region', { name: 'Hands-free voice' })).not.toBeInTheDocument());
    rendered.rerender(<LiveVoicePanel title="Chat" {...props} startRequest={2} />);
    fireEvent.click(await screen.findByRole('checkbox', { name: 'Enable mobile audio testing' }));
    fireEvent.click(screen.getByRole('button', { name: 'Start voice' }));
    await waitFor(() => expect(client.startLiveVoice).toHaveBeenCalledTimes(2));
  });
  it('reports unsupported media only after a start request', async () => {
    media.reason = 'Install an app build with native hands-free audio support.';
    const client = gateway();
    render(<LiveVoicePanel title="Chat" client={client} sid="s" startRequest={1} disabled={false} onActive={vi.fn()} onBegin={vi.fn()} />);
    expect(await screen.findByText(media.reason)).toBeInTheDocument();
    expect(client.startLiveVoice).not.toHaveBeenCalled();
  });
  it('offers separate mute, speech stop, task cancel and mode end actions', async () => {
    const client = gateway();
    const onActive = vi.fn();
    const props = { client, sid: 's', disabled: false, onActive, onBegin: vi.fn() };
    const rendered = render(<LiveVoicePanel title="Chat" {...props} startRequest={1} />);
    await waitFor(() => expect(client.startLiveVoice).toHaveBeenCalled());
    await act(async () => {
      Socket.last.onmessage?.({ data: JSON.stringify({ type: 'session.ready', state, capabilities: {}, limits: {} }) });
    });
    fireEvent.click(screen.getByRole('button', { name: 'Mute microphone' }));
    expect(screen.getByRole('button', { name: 'Unmute microphone' })).toHaveAttribute('aria-pressed', 'true');
    // Nothing speaks yet, so there is no speech to stop.
    expect(screen.queryByRole('button', { name: 'Stop speech' })).not.toBeInTheDocument();
    await act(async () => {
      Socket.last.onmessage?.({ data: JSON.stringify({ type: 'utterance.admitted', utterance_id: 1, turn_id: 't', idempotency_key: 'v:1', status: 'running' }) });
      Socket.last.onmessage?.({ data: JSON.stringify({ type: 'session.state', state: { ...state, agent: 'running', running_turn_id: 't' } }) });
      Socket.last.onmessage?.({ data: JSON.stringify({ type: 'utterance.admitted', utterance_id: 2, turn_id: 'q', idempotency_key: 'v:2', status: 'queued' }) });
    });
    fireEvent.click(screen.getByRole('button', { name: 'More voice controls' }));
    fireEvent.click(screen.getByRole('button', { name: 'Cancel voice task' }));
    expect(Socket.last.send).toHaveBeenCalledWith(JSON.stringify({ type: 'task.cancel', turn_id: 't' }));
    fireEvent.click(screen.getByRole('button', { name: 'End voice mode' }));
    await waitFor(() => expect(client.endLiveVoice).toHaveBeenCalled());
    expect(onActive).toHaveBeenLastCalledWith(false);
    rendered.rerender(<LiveVoicePanel title="Chat" {...props} startRequest={2} />);
    await waitFor(() => expect(client.startLiveVoice).toHaveBeenLastCalledWith('s', expect.any(String), true));
    rendered.unmount();
    expect(media.close).toHaveBeenCalledTimes(1);
  });
  // Regression, user report: the voice ended when the phone opened another session.
  it('keeps the voice of a closed session, shows it on return and refuses a second voice', async () => {
    const client = gateway();
    const props = { client, disabled: false, onActive: vi.fn(), onBegin: vi.fn() };
    const first = render(<LiveVoicePanel title="Chat" {...props} sid="a" startRequest={1} />);
    await waitFor(() => expect(client.startLiveVoice).toHaveBeenCalledTimes(1));
    await act(async () => {
      Socket.last.onmessage?.({ data: JSON.stringify({ type: 'session.ready', state, capabilities: {}, limits: {} }) });
    });
    first.unmount();
    expect(client.endLiveVoice).not.toHaveBeenCalled();
    expect(media.close).not.toHaveBeenCalled();
    const other = render(<LiveVoicePanel title="Chat" {...props} sid="b" startRequest={1} />);
    expect(
      await screen.findByText('Hands-free voice is live in another session. End it there first.'),
    ).toBeInTheDocument();
    expect(client.startLiveVoice).toHaveBeenCalledTimes(1);
    other.unmount();
    render(<LiveVoicePanel title="Chat" {...props} sid="a" />);
    fireEvent.click(screen.getByRole('button', { name: 'Mute microphone' }));
    expect(Socket.last.send).toHaveBeenCalledWith(JSON.stringify({ type: 'capture.mute', muted: true }));
    fireEvent.click(screen.getByRole('button', { name: 'End voice mode' }));
    await waitFor(() => expect(client.endLiveVoice).toHaveBeenCalledTimes(1));
  });
  it('ends a pending connection and ignores its late capabilities', async () => {
    const client = gateway();
    let resolve!: (value: VoiceLiveCapabilities) => void;
    vi.mocked(client.liveVoiceCapabilities).mockImplementation(() => new Promise((done) => {
      resolve = done;
    }));
    const onActive = vi.fn();
    render(
      <LiveVoicePanel title="Chat" client={client} sid="s" startRequest={1} disabled={false}
        onActive={onActive} onBegin={vi.fn()} />,
    );
    await waitFor(() => expect(client.liveVoiceCapabilities).toHaveBeenCalled());
    fireEvent.click(screen.getByRole('button', { name: 'End voice mode' }));
    await act(async () => resolve(voiceCapabilities()));
    expect(client.startLiveVoice).not.toHaveBeenCalled();
    expect(onActive).toHaveBeenLastCalledWith(false);
    expect(screen.queryByRole('status')).not.toBeInTheDocument();
  });
  it('shows a connection failure and starts safely on retry', async () => {
    const client = gateway();
    vi.mocked(client.liveVoiceCapabilities).mockRejectedValueOnce(new Error('Gateway unreachable.'));
    render(
      <LiveVoicePanel title="Chat" client={client} sid="s" startRequest={1} disabled={false}
        onActive={vi.fn()} onBegin={vi.fn()} />,
    );
    expect(await screen.findByText('Gateway unreachable.')).toBeInTheDocument();
    fireEvent.click(screen.getByRole('button', { name: 'Retry voice' }));
    await waitFor(() => expect(client.startLiveVoice).toHaveBeenCalledTimes(1));
    expect(screen.queryByText('Gateway unreachable.')).not.toBeInTheDocument();
  });
  it('closes a stopped panel without a retry', async () => {
    const client = gateway();
    media.capture.mockRejectedValueOnce(new Error('Live audio stopped because the audio route changed.'));
    const props = { client, sid: 's', disabled: false, onActive: vi.fn(), onBegin: vi.fn() };
    const rendered = render(<LiveVoicePanel title="Chat" {...props} startRequest={1} />);
    await waitFor(() => expect(client.startLiveVoice).toHaveBeenCalledTimes(1));
    await act(async () => {
      Socket.last.onmessage?.({ data: JSON.stringify({ type: 'session.ready', state, capabilities: {}, limits: {} }) });
    });
    expect(await screen.findByRole('button', { name: 'Retry voice' })).toBeVisible();
    fireEvent.click(screen.getByRole('button', { name: 'Close voice panel' }));
    expect(screen.queryByRole('region', { name: 'Hands-free voice' })).not.toBeInTheDocument();
    expect(client.startLiveVoice).toHaveBeenCalledTimes(1);
    rendered.rerender(<LiveVoicePanel title="Chat" {...props} startRequest={2} />);
    await waitFor(() => expect(client.startLiveVoice).toHaveBeenCalledTimes(2));
  });
  it('closes a failed start without a retry', async () => {
    const client = gateway(false);
    render(<LiveVoicePanel title="Chat" client={client} sid="s" startRequest={1} disabled={false} onActive={vi.fn()} onBegin={vi.fn()} />);
    fireEvent.click(await screen.findByRole('button', { name: 'Close voice panel' }));
    expect(screen.queryByRole('region', { name: 'Hands-free voice' })).not.toBeInTheDocument();
    expect(client.liveVoiceCapabilities).toHaveBeenCalledTimes(1);
  });
});
