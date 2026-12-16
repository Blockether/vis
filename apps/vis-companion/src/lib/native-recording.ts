export type CaptureKind = 'audio' | 'camera' | 'screen';

export type Capture = {
  stream: MediaStream;
  analyser: AnalyserNode;
  stop: () => void;
};

// Codex caps decoded audio at 50 MiB.
const audioLimit = 50 * 1024 * 1024;

function wav(rate: number, chunks: Int16Array<ArrayBuffer>[], bytes: number) {
  const header = new DataView(new ArrayBuffer(44));
  header.setUint32(0, 0x52494646); // RIFF
  header.setUint32(4, bytes + 36, true);
  header.setUint32(8, 0x57415645); // WAVE
  header.setUint32(12, 0x666d7420); // fmt
  header.setUint32(16, 16, true);
  header.setUint16(20, 1, true); // PCM
  header.setUint16(22, 1, true); // mono
  header.setUint32(24, rate, true);
  header.setUint32(28, rate * 2, true);
  header.setUint16(32, 2, true);
  header.setUint16(34, 16, true);
  header.setUint32(36, 0x64617461); // data
  header.setUint32(40, bytes, true);
  return new Blob([header, ...chunks], { type: 'audio/wav' });
}

export async function recordMedia(
  kind: CaptureKind,
  signal: AbortSignal,
  ready: (capture: Capture) => void,
  maxBytes = 32 * 1024 * 1024,
  compactAudio = false,
): Promise<Blob> {
  const devices = navigator.mediaDevices;
  if (!devices?.getUserMedia || !window.AudioContext) {
    throw new Error('Recording needs a secure page (HTTPS) and microphone support.');
  }
  if (kind === 'screen' && !devices.getDisplayMedia) {
    throw new Error('Screen recording is unavailable on this device.');
  }
  if (kind !== 'audio' && !window.MediaRecorder?.isTypeSupported?.('video/mp4')) {
    throw new Error('This browser cannot record MP4. Attach an existing MP4 file instead.');
  }

  const aac = kind === 'audio' && compactAudio && window.MediaRecorder?.isTypeSupported?.('audio/mp4;codecs=mp4a.40.2');
  const context = new AudioContext();
  const tracks: MediaStreamTrack[] = [];
  let rejectCapture: ((error: unknown) => void) | undefined;
  let recorder: MediaRecorder | undefined;
  let processor: ScriptProcessorNode | undefined;
  function release() {
    if (signal.aborted) rejectCapture?.(signal.reason);
    if (recorder?.state === 'recording') recorder.stop();
    if (processor) processor.onaudioprocess = null;
    if (context.state !== 'closed') void context.close().catch(() => undefined);
    for (const track of tracks.splice(0)) track.stop();
  }
  signal.addEventListener('abort', release, { once: true });
  function own(stream: MediaStream) {
    tracks.push(...stream.getTracks());
    // Permission prompts cannot be aborted. Release late grants in finally.
    signal.throwIfAborted();
    return stream;
  }

  try {
    const stream = kind === 'screen'
      ? own(await devices.getDisplayMedia({ video: true, audio: false }))
      : own(await devices.getUserMedia({ audio: aac ? { channelCount: 1 } : true, video: kind === 'camera' }));
    if (kind === 'screen') {
      const mic = own(await devices.getUserMedia({ audio: true }));
      stream.addTrack(mic.getAudioTracks()[0]);
    }
    await context.resume();
    signal.throwIfAborted();
    if (tracks.some((track) => track.readyState === 'ended') || context.state !== 'running') {
      throw new Error('Recording could not start. Check your devices and try again.');
    }
    const source = context.createMediaStreamSource(stream);
    const analyser = context.createAnalyser();
    source.connect(analyser);
    let bytes = 0;
    const result = await new Promise<Blob>((resolve, reject) => {
      rejectCapture = reject;
      let stop: () => void;
      if (kind === 'audio' && !aac) {
        // Keep device-rate PCM without routing the microphone to the speakers.
        const chunks: Int16Array<ArrayBuffer>[] = [];
        const limit = Math.min(maxBytes, audioLimit) - 44;
        processor = context.createScriptProcessor(4096, 1, 1);
        processor.onaudioprocess = ({ inputBuffer }) => {
          const input = inputBuffer.getChannelData(0);
          const pcm = new Int16Array(Math.min(input.length, Math.max(0, Math.floor((limit - bytes) / 2))));
          for (let i = 0; i < pcm.length; i++) {
            pcm[i] = Math.max(-32768, Math.min(32767, input[i] * 32768));
          }
          chunks.push(pcm);
          bytes += pcm.byteLength;
          if (bytes + 2 > limit) stop();
        };
        source.connect(processor);
        // The output buffer stays silent; connect it so WebKit pulls the graph.
        processor.connect(context.destination);
        stop = () => resolve(wav(context.sampleRate, chunks, bytes));
      } else {
        const chunks: Blob[] = [];
        const mp4 = new MediaRecorder(stream, aac
          ? { mimeType: 'audio/mp4;codecs=mp4a.40.2', audioBitsPerSecond: 64_000 }
          : { mimeType: 'video/mp4', videoBitsPerSecond: 2_000_000 });
        recorder = mp4;
        stop = () => {
          if (mp4.state === 'recording') mp4.stop();
        };
        mp4.ondataavailable = ({ data }) => {
          chunks.push(data);
          bytes += data.size;
          // Leave space for the final MP4 chunk.
          if (bytes + 2 * data.size >= maxBytes) stop();
        };
        mp4.onerror = () => reject(new Error('MP4 recording failed.'));
        mp4.onstop = () => resolve(new Blob(chunks, { type: aac ? 'audio/mp4' : 'video/mp4' }));
        mp4.start(1000);
      }
      for (const track of tracks) track.addEventListener('ended', stop, { once: true });
      context.onstatechange = () => {
        if (context.state === 'suspended') stop();
      };
      ready({ stream, analyser, stop });
    });
    if (result.size > maxBytes) throw new Error('Recording is too large. Try a shorter clip.');
    if (!bytes) throw new Error('Nothing was recorded. Try a longer recording.');
    return result;
  } finally {
    signal.removeEventListener('abort', release);
    release();
  }
}
