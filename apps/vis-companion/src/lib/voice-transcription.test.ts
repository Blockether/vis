// A dictation used to be ONE opaque POST: the app said "Transcribing on your
// machine…" from the moment the microphone stopped until the words appeared,
// and the socket that held the request was also the only thing holding the
// result. These pin the replacement — bytes reported while they upload, then the
// gateway PUSHING the job's own phase and percentage until the transcript
// arrives in the closing frame. Nothing here may poll.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { gatewayCall, mockGateway, reply, type GatewayCall } from '../test-gateway';
import { GatewayClient, GatewayError, onTurnSending } from './gateway';
import type { GatewayConn, VoiceProgress } from './types';
import type { VoiceJob } from './wire.generated';

// `gateway.ts` arms its request timeouts on `window`, which the node environment lacks.
vi.hoisted(() => { (globalThis as { window?: unknown }).window ??= globalThis; });

const CONN: GatewayConn = { id: 'gw', url: 'http://gateway.example.com:7777', token: 'secret' };

/** What the fake upload answers, and what it recorded. */
const upload = {
  status: 202,
  body: {} as unknown,
  headers: {} as Record<string, string>,
  sentBytes: 0,
  call: undefined as GatewayCall | undefined,
};

class FakeXhr {
  upload: { onprogress: ((event: ProgressEvent) => void) | null } = {
    onprogress: null,
  };
  status = 0;
  responseText = '';
  timeout = 0;
  onload: (() => void) | null = null;
  onerror: (() => void) | null = null;
  ontimeout: (() => void) | null = null;
  onabort: (() => void) | null = null;

  open(method: string, url: string): void {
    upload.call = gatewayCall(url, { method });
  }

  setRequestHeader(key: string, value: string): void {
    upload.headers[key.toLowerCase()] = value;
  }

  abort(): void {
    this.onabort?.();
  }

  send(body: Blob): void {
    upload.sentBytes = body.size;
    // The browser streams the body, THEN delivers the response.
    queueMicrotask(() => {
      this.upload.onprogress?.({
        lengthComputable: true,
        loaded: body.size / 2,
        total: body.size,
      } as ProgressEvent);
      this.status = upload.status;
      this.responseText = JSON.stringify(upload.body);
      this.onload?.();
    });
  }
}

/** One `voice.job` frame, exactly as the gateway writes it. */
function frame(job: Partial<VoiceJob>): string {
  return `event: voice.job\ndata: ${JSON.stringify(job)}\n\n`;
}

/** A body that hands the reader one chunk at a time, in order. */
function sseBody(chunks: string[]): ReadableStream<Uint8Array> {
  const encoder = new TextEncoder();
  let next = 0;
  return new ReadableStream<Uint8Array>({
    pull(controller) {
      if (next >= chunks.length) {
        controller.close();
        return;
      }
      controller.enqueue(encoder.encode(chunks[next++]));
    },
  });
}

/** A gateway that streams the job and forgets it when asked. */
const gatewayStreams = (...chunks: string[]) => mockGateway({
  voiceJobEvents: () => new Response(sseBody(chunks)),
  deleteVoiceJob: { is_forgotten: true },
});

beforeEach(() => {
  upload.status = 202;
  upload.body = {};
  upload.headers = {};
  upload.sentBytes = 0;
  upload.call = undefined;
  (globalThis as { XMLHttpRequest?: unknown }).XMLHttpRequest = FakeXhr;
});

afterEach(() => {
  delete (globalThis as { XMLHttpRequest?: unknown }).XMLHttpRequest;
});

const wav = () => new Blob([new Uint8Array(4096)], { type: 'audio/wav' });

describe('transcribeVoice', () => {
  it('distinguishes blank speech from silence', async () => {
    upload.body = {
      id: 'vj_blank', phase: 'done', progress: 100, is_done: true, text: '',
      speech_spans: [{ start_ms: 190, end_ms: 4345 }],
    };
    await expect(new GatewayClient(CONN).transcribeVoice('s1', wav()))
      .resolves.toEqual({ text: '', speechDetected: true });
  });

  it('reports the upload, then every pushed frame, and returns the transcript', async () => {
    upload.body = {
      id: 'vj_1',
      engine: 'gigaam-local',
      phase: 'queued',
      progress: 0,
      is_done: false,
    };
    const done = frame({
      id: 'vj_1',
      engine: 'gigaam-local',
      phase: 'done',
      progress: 100,
      is_done: true,
      text: 'add this to the prompt',
    });
    const gateway = gatewayStreams(
      ': ping\n\n',
      frame({
        id: 'vj_1',
        engine: 'gigaam-local',
        phase: 'preparing',
        progress: 30,
        is_done: false,
      }),
      frame({
        id: 'vj_1',
        engine: 'gigaam-local',
        phase: 'transcribing',
        progress: 50,
        is_done: false,
      }),
      // A frame split across two reads is still ONE frame.
      done.slice(0, 20),
      done.slice(20),
    );

    const seen: VoiceProgress[] = [];
    const client = new GatewayClient(CONN);
    const transcript = await client.transcribeVoice('s1', wav(), {
      onProgress: (progress) => seen.push(progress),
      engine: 'gigaam-local',
    });

    expect(transcript.text).toBe('add this to the prompt');
    // The audio really was uploaded, with the auth and content type of a POST.
    expect(upload.sentBytes).toBe(4096);
    expect(upload.headers['content-type']).toBe('audio/wav');
    expect(upload.headers['authorization']).toBe('Bearer secret');
    expect(upload.call).toMatchObject({
      route: 'transcribeVoice', params: { sid: 's1' }, query: { preserve_audio: 'true', engine: 'gigaam-local' },
    });
    // SENDING is distinct from TRANSCRIBING, and each carries its own number.
    expect(seen.map((p) => `${p.phase}:${p.progress}`)).toEqual([
      'uploading:0',
      'uploading:50',
      'uploading:100',
      'queued:0',
      'preparing:30',
      'transcribing:50',
      'done:100',
    ]);
    expect(seen.at(-1)?.engine).toBe('gigaam-local');
    // ONE GET, and it is the job's own stream: the client never asks again.
    expect(gateway.calls).toMatchObject([
      { route: 'voiceJobEvents', params: { 'job-id': 'vj_1' } },
      { route: 'deleteVoiceJob', params: { 'job-id': 'vj_1' } },
    ]);
  });

  it('ignores every frame that is not named `voice.job`', async () => {
    // This client used to take ANY JSON with an `id` off the socket, so a session
    // event, an intermediary's notice, or a future frame kind sharing the
    // connection would have been painted as transcription progress.
    upload.body = { id: 'vj_4', phase: 'queued', progress: 0, is_done: false };
    gatewayStreams(
      // A session-log frame, cursor and all: same framing, different resource.
      'id: 12\nevent: turn.delta\ndata: {"id":"vj_4","phase":"transcribing","progress":99}\n\n',
      // A frame that names nothing is just as unidentified.
      'data: {"id":"vj_4","phase":"transcribing","progress":98}\n\n',
      frame({ id: 'vj_4', phase: 'transcribing', progress: 10, is_done: false }),
      frame({
        id: 'vj_4',
        phase: 'done',
        progress: 100,
        is_done: true,
        text: 'only the named frames counted',
      }),
    );

    const seen: VoiceProgress[] = [];
    const client = new GatewayClient(CONN);
    const transcript = await client.transcribeVoice('s1', wav(), {
      onProgress: (progress) => seen.push(progress),
    });

    expect(transcript.text).toBe('only the named frames counted');
    expect(seen.map((p) => `${p.phase}:${p.progress}`)).toEqual([
      'uploading:0',
      'uploading:50',
      'uploading:100',
      'queued:0',
      'transcribing:10',
      'done:100',
    ]);
  });

  it("fails with the engine's own reason, not a dead spinner", async () => {
    upload.body = { id: 'vj_2', phase: 'queued', progress: 0, is_done: false };
    gatewayStreams(
      frame({
        id: 'vj_2',
        phase: 'failed',
        progress: 40,
        is_done: true,
        error: 'Voice recording too short - try again',
      }),
    );

    const client = new GatewayClient(CONN);
    await expect(client.transcribeVoice('s1', wav())).rejects.toThrowError(
      'Voice recording too short - try again',
    );
  });

  it('says so when the stream ends before the transcript, instead of hanging', async () => {
    upload.body = { id: 'vj_3', phase: 'queued', progress: 0, is_done: false };
    gatewayStreams(frame({ id: 'vj_3', phase: 'transcribing', progress: 10, is_done: false }));

    const client = new GatewayClient(CONN);
    await expect(client.transcribeVoice('s1', wav())).rejects.toThrowError(
      /ended before the transcript/,
    );
  });

  it('refuses the recording when the engine is not ready yet', async () => {
    // 425 Too Early: the gateway never blocks a request thread on a download.
    upload.status = 425;
    upload.body = {
      error: {
        type: 'engine-not-ready',
        message: 'the transcription engine is not ready (downloading)',
        model: { status: 'downloading', progress: 12 },
      },
    };
    const gateway = gatewayStreams();

    const client = new GatewayClient(CONN);
    const failure = await client.transcribeVoice('s1', wav()).catch((cause: unknown) => cause);
    expect(failure).toBeInstanceOf(GatewayError);
    expect((failure as GatewayError).status).toBe(425);
    expect((failure as GatewayError).message).toBe(
      'the transcription engine is not ready (downloading)',
    );
    // Nothing was streamed: there is no job to watch.
    expect(gateway.calls).toEqual([]);
  });
});

describe('submitTurn with an attached recording', () => {
  const memo = { filename: 'memo.m4a', media_type: 'audio/mp4', base64: btoa('x'.repeat(3000)) };

  const turnsEndpoint = () => mockGateway({ submitTurn: reply(202, { turn_id: 't1', status: 'running' }) });

  it('reports the upload percent and marks the session as sending before the turn exists', async () => {
    upload.status = 201;
    upload.body = { upload_id: 'u1', size: 3000 };
    const gateway = turnsEndpoint();
    const heard: boolean[] = [];
    const stop = onTurnSending((_sid, _gateway, isSending) => heard.push(isSending));
    const seen: number[] = [];
    try {
      await new GatewayClient(CONN).submitTurn('s1', 'listen', {
        attachments: [memo],
        onUploadProgress: (percent) => seen.push(percent),
      });
    } finally {
      stop();
    }
    expect(seen).toEqual([50, 100]);
    expect(heard).toEqual([true]);
    expect(upload.call).toMatchObject({ route: 'uploadAttachment', params: { sid: 's1' } });
    expect(gateway.to('submitTurn')[0]?.body).toMatchObject({ attachments: [{ upload_id: 'u1' }] });
  });

  it('tells the list when the upload failed, and sends no turn', async () => {
    upload.status = 500;
    upload.body = { error: { type: 'internal', message: 'disk full' } };
    const gateway = turnsEndpoint();
    const heard: boolean[] = [];
    const stop = onTurnSending((_sid, _gateway, isSending) => heard.push(isSending));
    try {
      await expect(
        new GatewayClient(CONN).submitTurn('s1', 'listen', { attachments: [memo], onUploadProgress: () => {} }),
      ).rejects.toThrow('disk full');
    } finally {
      stop();
    }
    expect(heard).toEqual([true, false]);
    expect(gateway.calls).toEqual([]);
  });
});
