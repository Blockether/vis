import { mkdtempSync, mkdirSync, readFileSync, rmSync, writeFileSync, cpSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join } from 'node:path';
import { expect, it } from 'vitest';
import { embedOAuthPage, prepareAndroidOAuth } from './oauth-native.mjs';
import { createHash } from 'node:crypto';

it('uses the Companion auto palettes and primary button on the standalone page', () => {
  const read = (file) => readFileSync(new URL(file, import.meta.url), 'utf8');
  const catalog = read('../src/lib/themes.generated.css');
  const page = read('../../../resources/oauth-loopback.html');
  const [light, dark] = page.split('@media (prefers-color-scheme: dark)');
  for (const [mode, css] of [['light', light], ['dark', dark]]) {
    const palette = catalog.split(`[data-theme='blockether-${mode}'] {`)[1].split('}')[0];
    const root = css.split(':root {')[1].split('}')[0];
    for (const token of ['bg', 'fg', 'dialog-hint', 'line', 'primary', 'primary-fg', 'code-error']) {
      const declaration = palette.split('\n').find((line) => line.trim().startsWith(`--${token}:`));
      expect(root).toContain(declaration.trim());
    }
  }
  const button = page.split('button, a {')[1].split('}')[0];
  expect(button).toContain('background: var(--primary)');
  expect(button).toContain('color: var(--primary-fg)');
  expect(button).toContain('border-radius: 0');
});

it('returns to the app without replaying the authorization callback', () => {
  const page = JSON.parse(embedOAuthPage('"Sign-in received. Return to Vis."'));
  expect(page).toContain('href="com.blockether.viscompanion://return/vis"');
  expect(page).not.toContain('<script>');
});

it('allows the exact close-tab script in both desktop receivers', () => {
  const read = (file) => readFileSync(new URL(`../../../${file}`, import.meta.url), 'utf8');
  const script = read('resources/oauth-loopback.html').split('<script>')[1].split('</script>')[0];
  const digest = createHash('sha256').update(script).digest('base64');
  for (const file of [
    'apps/vis-tui/crates/vis-tui/src/settings/oauth.rs',
    'crates/gateway/vis-llm/src/native/oauth_loopback.rs',
  ]) {
    expect(read(file)).toContain(`script-src 'sha256-${digest}'`);
  }
});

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
