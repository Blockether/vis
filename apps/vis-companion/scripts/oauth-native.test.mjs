import { mkdtempSync, mkdirSync, readFileSync, rmSync, writeFileSync, cpSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { expect, it } from 'vitest';
import { prepareAndroidOAuth } from './oauth-native.mjs';

it('stamps and registers the tested Android receiver idempotently, without release secrets', () => {
  const root = mkdtempSync(join(tmpdir(), 'vis-oauth-'));
  try {
    const java = join(root, 'android/app/src/main/java/com/blockether/viscompanion');
    mkdirSync(java, { recursive: true });
    const activity = join(java, 'MainActivity.java');
    writeFileSync(activity, 'super.onCreate(savedInstanceState);');
    const manifest = join(root, 'android/app/src/main/AndroidManifest.xml');
    writeFileSync(manifest, '<manifest>\n    <application>\n    </application>\n</manifest>\n');
    cpSync(new URL('../native', import.meta.url), join(root, 'native'), {
      recursive: true,
      filter: (path) => !String(path).includes('.build'),
    });
    prepareAndroidOAuth(root, 'com.blockether.viscompanion');
    const before = readFileSync(activity, 'utf8');
    const declared = readFileSync(manifest, 'utf8');
    prepareAndroidOAuth(root, 'com.blockether.viscompanion');
    expect(readFileSync(activity, 'utf8')).toBe(before);
    expect(readFileSync(manifest, 'utf8')).toBe(declared);
    // Regression, emulator: a frozen app did not accept the return until the person opened Vis.
    expect(declared.match(/<service android:name=".OAuthReturnService"[^>]*>/g)).toEqual([
      '<service android:name=".OAuthReturnService" android:exported="false" android:foregroundServiceType="shortService" />',
    ]);
    expect(declared.match(/android.permission.FOREGROUND_SERVICE"/g)).toHaveLength(1);
    expect(readFileSync(join(java, 'OAuthReturnService.java'), 'utf8')).toContain('FOREGROUND_SERVICE_TYPE_SHORT_SERVICE');
    expect(before.match(/registerPlugin\(OAuthLoopbackPlugin.class\)/g)).toHaveLength(1);
    expect(readFileSync(join(java, 'OAuthLoopback.java'), 'utf8')).toContain('class OAuthLoopback');
    expect(readFileSync(join(java, 'OAuthLoopback.java'), 'utf8')).toContain('<!doctype html>');
    expect(readFileSync(join(java, 'OAuthLoopbackPlugin.java'), 'utf8')).toContain(
      'name = "OAuthLoopback"',
    );
    expect(
      readFileSync(
        join(root, 'android/app/src/test/java/com/blockether/viscompanion/OAuthLoopbackTest.java'),
        'utf8',
      ),
    ).toContain('@Test');
  } finally {
    rmSync(root, { recursive: true, force: true });
  }
});
