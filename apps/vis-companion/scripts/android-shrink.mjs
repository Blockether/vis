#!/usr/bin/env node
/**
 * R8 removes the code and resources that the release app never uses. It does not see a call
 * by name, and Capacitor calls each plugin by name. Run this file after R8: it reads the
 * report of kept members and fails when a plugin class or method is not in it.
 */
import { readFileSync, readdirSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { configureAndroidPushPlugin } from './android-push-plugin.mjs';

const scaffold = /^( *)minifyEnabled false\n *proguardFiles getDefaultProguardFile\('proguard-android\.txt'\), 'proguard-rules\.pro'$/m;
const rules = "rootProject.file('../native/android/release-rules.pro')";

export function shrinkRelease(gradle) {
  if (gradle.includes(rules)) return gradle;
  if (!scaffold.test(gradle)) throw new Error('Android build.gradle has no known release block');
  return gradle.replace(scaffold, (_, pad) => [
    'minifyEnabled true',
    'shrinkResources true',
    `proguardFiles getDefaultProguardFile('proguard-android-optimize.txt'), ${rules}`,
  ].map((line) => pad + line).join('\n'));
}

/**
 * Plugin classes and methods that are not in `seeds.txt` of R8: those of the Java and Kotlin
 * `sources`, and the plugin `classes` that the app lists, which can come without a source.
 */
export function lostPlugins(sources, seeds, classes = []) {
  const kept = new Set(seeds.split('\n').map((line) =>
    line.replace(/^(\S+): (?:.* )?(\w+)\(com\.getcapacitor\.PluginCall.*\)$/, '$1.$2')));
  const named = sources.flatMap((source) => {
    const name = /^@CapacitorPlugin\b[\s\S]*?\bclass (\w+)/m.exec(source)?.[1];
    if (!name) return [];
    const type = `${/^package ([\w.]+)/m.exec(source)[1]}.${name}`;
    const methods = source.matchAll(/@(?:PluginMethod|PermissionCallback|ActivityCallback)\b[\s\S]*?\b(?:void|fun) (\w+)\(/g);
    return [type, ...[...methods].map((method) => `${type}.${method[1]}`)];
  });
  if (!named.length) throw new Error('No Android plugin source found');
  return [...new Set([...classes, ...named])].filter((entry) => !kept.has(entry));
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const app = resolve(import.meta.dirname, '..');
  const main = join(app, 'android/app/src/main');
  // A build without Firebase leaves the push plugin out of the list. Its code is still there.
  const listed = configureAndroidPushPlugin(
    JSON.parse(readFileSync(join(main, 'assets/capacitor.plugins.json'), 'utf8')), true);
  const folders = [
    join(main, 'java'),
    join(app, 'node_modules/@capacitor/android/capacitor/src/main/java'),
    ...listed.map(({ pkg }) => join(app, 'node_modules', pkg, 'android/src/main')),
  ];
  const sources = folders.flatMap((folder) => readdirSync(folder, { recursive: true })
    .filter((file) => /\.(java|kt)$/.test(file)).map((file) => readFileSync(join(folder, file), 'utf8')));
  const seeds = readFileSync(join(app, 'android/app/build/outputs/mapping/release/seeds.txt'), 'utf8');
  const classes = listed.map(({ classpath }) => classpath);
  const lost = lostPlugins(sources, seeds, classes);
  if (lost.length) {
    console.error(`✗ R8 removed plugin code that JavaScript calls:\n  ${lost.join('\n  ')}`);
    process.exit(1);
  }
  console.log(`✓ R8 kept ${lostPlugins(sources, '', classes).length} plugin classes and methods`);
}
