import { readFileSync } from 'node:fs';

/** Files whose proprietary terms the user accepted, keyed by exact component ID. */
export const acceptedTerms = JSON.parse(readFileSync(new URL('../native/android/accepted-terms.json', import.meta.url), 'utf8'));

const old = /^dependencies\.constraints \{\n(?: {4}implementation '.*'\n)*\}\n\n/m;

/**
 * Keep the accepted versions in the app. Without ML Kit, Gradle would select older
 * Play services files, and the user did not accept those. A newer version that
 * another library asks for still wins, and the license check then refuses it.
 */
export function pinAcceptedVersions(gradle, accepted = acceptedTerms) {
  const clean = gradle.replace(old, '');
  const marker = /^dependencies \{$/m;
  if (!marker.test(clean)) throw new Error('Android build.gradle has no dependencies block');
  const pins = Object.keys(accepted).map((id) => `    implementation '${id}'\n`).join('');
  return clean.replace(marker, (line) => `dependencies.constraints {\n${pins}}\n\n${line}`);
}
