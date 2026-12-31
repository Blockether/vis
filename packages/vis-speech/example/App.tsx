import { Speech, type Dictation, type DictationUpdate, type Transcript } from '@blockether/vis-speech';
import { Asset } from 'expo-asset';
import {
  requestRecordingPermissionsAsync,
  setAudioModeAsync,
  useAudioStream,
} from 'expo-audio';
import { StatusBar } from 'expo-status-bar';
import { useEffect, useRef, useState } from 'react';
import { Button, ScrollView, StyleSheet, Text, View } from 'react-native';

const RATE = 16_000;

type Work = 'download' | 'load' | 'listen' | 'transcribe';

export default function App() {
  const [ready, setReady] = useState<boolean>();
  const [work, setWork] = useState<Work>();
  const [progress, setProgress] = useState(0);
  const [result, setResult] = useState<Transcript & { seconds?: number }>();
  const [live, setLive] = useState<DictationUpdate>();
  const dictation = useRef<Dictation>(undefined);
  const [error, setError] = useState<string>();
  const { stream } = useAudioStream({
    sampleRate: RATE,
    channels: 1,
    encoding: 'float32',
    onBuffer: ({ data }) => dictation.current?.feed(data),
  });

  const refresh = async () => setReady((await Speech.status()) === 'ready');

  /** Shows one job at a time and the reason when it fails. */
  const run = async (next: Work, job: () => Promise<void>) => {
    setWork(next);
    setProgress(0);
    setError(undefined);
    try {
      await job();
    } catch (cause) {
      setError(cause instanceof Error ? cause.message : String(cause));
      await refresh();
    } finally {
      setWork(undefined);
    }
  };

  useEffect(() => {
    refresh().catch((cause: unknown) => setError(String(cause)));
  }, []);

  const download = () =>
    run('download', async () => {
      await Speech.download({ onProgress: setProgress });
      await refresh();
    });

  const transcribe = (uri: string) =>
    run('transcribe', async () => {
      const start = performance.now();
      const transcript = await Speech.transcribe(uri, {
        language: 'pl',
        mode: 'clean',
        onProgress: setProgress,
      });
      const seconds = (performance.now() - start) / 1000;
      setResult({ ...transcript, seconds });
    });

  const transcribeSample = async () => {
    const [sample] = await Asset.loadAsync(require('./assets/sample-pl.wav'));
    if (sample?.localUri) await transcribe(sample.localUri);
  };

  const dictate = async () => {
    setError(undefined);
    setResult(undefined);
    setWork('load');
    try {
      const { granted } = await requestRecordingPermissionsAsync();
      if (!granted) throw new Error('Allow the microphone in Settings');
      await setAudioModeAsync({ allowsRecording: true, playsInSilentMode: true });
      dictation.current = await Speech.dictate({
        language: 'pl',
        mode: 'clean',
        onUpdate: (update) => {
          setLive(update);
          if (update.ended) stop();
        },
      });
      await stream.start();
      // Android can fall back to another rate.
      if (stream.sampleRate !== RATE) {
        throw new Error(`The microphone records at ${stream.sampleRate} Hz`);
      }
      setWork('listen');
    } catch (cause) {
      stream.stop();
      await dictation.current?.cancel();
      dictation.current = undefined;
      setLive(undefined);
      setError(cause instanceof Error ? cause.message : String(cause));
      setWork(undefined);
    }
  };

  /** Runs once for each dictation: after silence or after the button. */
  const stop = async () => {
    const open = dictation.current;
    if (!open) return;
    dictation.current = undefined;
    stream.stop();
    await run('transcribe', async () => setResult(await open.finish()));
    setLive(undefined);
  };

  return (
    <View style={styles.screen}>
      <StatusBar style="light" />
      {ready === false && (
        <Button
          title={`Download models (${Math.round(Speech.modelBytes / 1e6)} MB)`}
          disabled={work !== undefined}
          onPress={download}
        />
      )}
      {ready && (
        <View style={styles.row}>
          {work === 'listen' ? (
            <Button title="Stop" onPress={stop} />
          ) : (
            <Button title="Dictate" disabled={work !== undefined} onPress={dictate} />
          )}
          <Button
            title="Transcribe sample"
            disabled={work !== undefined}
            onPress={transcribeSample}
          />
          {work === 'transcribe' && !live && <Button title="Cancel" onPress={Speech.cancel} />}
        </View>
      )}
      {(work === 'download' || (work === 'transcribe' && !live)) && (
        <Text style={styles.text}>{Math.round(progress * 100)}%</Text>
      )}
      {work === 'load' && <Text style={styles.text}>Loading</Text>}
      {live && (
        <ScrollView>
          <Text style={styles.transcript}>
            {live.text && `${live.text} `}
            <Text style={styles.preview}>{live.preview}</Text>
          </Text>
        </ScrollView>
      )}
      {error && <Text style={styles.error}>{error}</Text>}
      {result && (
        <ScrollView>
          <Text style={styles.transcript}>{result.text || 'No speech'}</Text>
          {result.seconds !== undefined && (
            <Text style={styles.text}>{result.seconds.toFixed(1)} s</Text>
          )}
          {result.words.map((word, index) => (
            <View key={index} style={styles.word}>
              <Text style={styles.time}>{(word.start_ms / 1000).toFixed(2)}</Text>
              <Text style={[styles.text, styles.grow]}>{word.text}</Text>
              <Text style={styles.time}>{word.confidence?.toFixed(2)}</Text>
            </View>
          ))}
        </ScrollView>
      )}
    </View>
  );
}

const styles = StyleSheet.create({
  screen: { flex: 1, backgroundColor: '#000', padding: 16, paddingTop: 72, gap: 16 },
  row: { flexDirection: 'row', gap: 16 },
  text: { color: '#fff', fontSize: 16 },
  error: { color: '#ff6961', fontSize: 16 },
  transcript: { color: '#fff', fontSize: 24, marginBottom: 8 },
  preview: { color: '#8ab4f8' },
  word: { flexDirection: 'row', gap: 16, paddingVertical: 4 },
  grow: { flex: 1 },
  time: { color: '#fff', fontSize: 16, fontVariant: ['tabular-nums'], minWidth: 48 },
});
