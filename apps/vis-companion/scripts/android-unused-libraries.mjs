/**
 * Keep libraries that the app never uses out of its runtime.
 * - JUnit and Hamcrest: `io.ionic.libs:ioncamera-android` lists JUnit as a runtime dependency.
 * - ML Kit: the barcode scanner uses it only for `scanningLibrary: 'mlkit'`. `src/lib/scan.ts`
 *   selects ZXing.
 * Unit and device tests have their own classpaths and keep these libraries.
 */
const groups = ['junit', 'org.hamcrest', 'com.google.mlkit'];

export function excludeUnusedLibraries(gradle) {
  const block = `configurations.matching { it.name in ['debugRuntimeClasspath', 'releaseRuntimeClasspath'] }.configureEach {
${groups.map((group) => `    exclude group: '${group}'`).join('\n')}
}

`;
  // An older run can have written a block with fewer groups.
  const clean = gradle.replace(/^configurations\.matching \{ it\.name in \['debugRuntimeClasspath'[^\n]*\n(?: {4}exclude group: [^\n]*\n)*\}\n\n/m, '');
  const marker = /^dependencies \{$/m;
  if (!marker.test(clean)) throw new Error('Android build.gradle has no dependencies block');
  return clean.replace(marker, () => `${block}dependencies {`);
}
