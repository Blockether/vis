import { Directory, File, Paths } from 'expo-file-system';

import models from '../resources/models.json';
import { engine } from './engine';

export type DownloadOptions = {
  /** Gets the finished part, from 0 to 1. */
  onProgress?: (progress: number) => void;
  signal?: AbortSignal;
};

const files = models.flatMap((model) =>
  model.files.map((file) => ({ ...file, directory: model['install-dir'] })),
);

/** The size of all model files in bytes. */
export const modelBytes = files.reduce((sum, file) => sum + file.bytes, 0);

/** Downloads and installs the models. Finished files stay for the next try. */
export async function downloadModels({ onProgress, signal }: DownloadOptions) {
  const download = new Directory(Paths.cache, 'vis-speech');
  let finished = 0;

  for (const { directory, path, url, bytes, sha256 } of files) {
    const parent = new Directory(download, directory);
    if (!new File(parent, path).exists) {
      parent.create({ intermediates: true, idempotent: true });
      const partial = new File(parent, `${path}.part`);
      if (partial.exists) partial.delete();

      const task = File.createDownloadTask(url, partial, {
        signal,
        // iOS sends a BigInt here, although the type says number.
        onProgress: ({ bytesWritten }) =>
          onProgress?.((finished + Number(bytesWritten)) / modelBytes),
      });
      await task.downloadAsync();
      if ((await partial.digest('SHA-256')) !== sha256) {
        partial.delete();
        throw new Error(`The download of ${path} is damaged`);
      }
      signal?.throwIfAborted();
      await partial.move(new File(parent, path));
    }
    finished += bytes;
    onProgress?.(finished / modelBytes);
  }

  await engine.install(download.uri);
}
