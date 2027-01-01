import { existsSync, readFileSync } from 'node:fs';
import { expect, test } from 'vitest';
import { lostPlugins, shrinkRelease } from './android-shrink.mjs';

const scaffold = `android {
    buildTypes {
        release {
            signingConfig signingConfigs.release
            minifyEnabled false
            proguardFiles getDefaultProguardFile('proguard-android.txt'), 'proguard-rules.pro'
        }
    }
}
`;

test('shrinks the release app with the tracked rules', () => {
  const gradle = shrinkRelease(scaffold);
  expect(gradle).toContain(`            minifyEnabled true
            shrinkResources true
            proguardFiles getDefaultProguardFile('proguard-android-optimize.txt'), rootProject.file('../native/android/release-rules.pro')
        }`);
  expect(existsSync(new URL('../native/android/release-rules.pro', import.meta.url))).toBe(true);
  expect(shrinkRelease(gradle)).toBe(gradle);
});

test('refuses a scaffold with another release block', () => {
  expect(() => shrinkRelease('android {}')).toThrow(/release block/);
});

test('names each plugin class and method that R8 removed', () => {
  const source = readFileSync(new URL('../native/android/LiveVoicePlugin.java', import.meta.url), 'utf8');
  const type = 'com.blockether.viscompanion.LiveVoicePlugin';
  const seeds = lostPlugins([source], '').map((entry) => entry === type ? type
    : `${type}: void ${entry.slice(type.length + 1)}(com.getcapacitor.PluginCall)`);
  expect(seeds).toContain(`${type}: void capturePermission(com.getcapacitor.PluginCall)`);
  expect(lostPlugins([source], seeds.join('\n'))).toEqual([]);
  expect(lostPlugins([source], seeds.filter((line) => !line.includes(' prepare(')).join('\n'))).toEqual([`${type}.prepare`]);
  // A listed plugin can come as a built library, without a source.
  expect(lostPlugins([source], seeds.join('\n'), [type, 'com.example.BuiltPlugin'])).toEqual(['com.example.BuiltPlugin']);
  expect(() => lostPlugins([], seeds.join('\n'))).toThrow(/No Android plugin/);
});
