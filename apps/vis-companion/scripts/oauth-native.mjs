import { existsSync, mkdirSync, readFileSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';

/** Embed the shared page in the Java and Swift receivers, which run before token exchange. */
export function embedOAuthPage(source) {
  const template = readFileSync(new URL('../../../resources/oauth-loopback.html', import.meta.url), 'utf8');
  const page = (state, title, message) => JSON.stringify(template
    .replace(/<!-- desktop -->[\s\S]*?<!-- \/desktop -->/, '<a href="com.blockether.viscompanion://return/vis">Return to Vis</a>')
    .replaceAll('{{state}}', state)
    .replaceAll('{{title}}', title)
    .replaceAll('{{message}}', message));
  return source
    .replace('"Invalid sign-in return."', () => page('error', 'Sign-in failed', 'This link doesn’t match the pending request. Start sign-in again in Vis.'))
    .replace('"Sign-in received. Return to Vis."', () => page('received', 'Sign-in received', 'Return to Vis to see the result.'));
}

/** The generated host gets the same native sources exercised by the socket tests.
 * Also callable for local native verification, without running release/keychain preparation.
 */
export function prepareAndroidOAuth(root, appId) {
  if (!/^[a-zA-Z][\w]*(?:\.[a-zA-Z][\w]*)+$/.test(appId))
    throw new Error('Invalid Android package');
  const app = join(root, 'android/app/src');
  const packagePath = appId.split('.');
  const main = join(app, 'main/java', ...packagePath);
  const activity = join(main, 'MainActivity.java');
  const before = readFileSync(activity, 'utf8');
  if (!before.includes('registerPlugin(OAuthLoopbackPlugin.class);')) {
    const marker = 'super.onCreate(savedInstanceState);';
    if (!before.includes(marker))
      throw new Error('Android activity has no plugin registration seam');
    writeFileSync(
      activity,
      before.replace(marker, 'registerPlugin(OAuthLoopbackPlugin.class);\n        ' + marker),
    );
  }
  for (const [directory, target, files] of [
    ['android', main, ['OAuthLoopback.java', 'OAuthLoopbackPlugin.java', 'OAuthReturnService.java']],
    ['android-test', join(app, 'test/java', ...packagePath), ['OAuthLoopbackTest.java']],
  ]) {
    mkdirSync(target, { recursive: true });
    for (const file of files) {
      const code = readFileSync(join(root, 'native', directory, file), 'utf8').replace(
        'package com.blockether.viscompanion;',
        `package ${appId};`,
      );
      const source = file === 'OAuthLoopback.java' ? embedOAuthPage(code) : code;
      const path = join(target, file);
      if (!existsSync(path) || readFileSync(path, 'utf8') !== source) writeFileSync(path, source);
    }
  }
  // A short foreground service keeps Vis unfrozen while the browser shows the sign-in page.
  const manifestPath = join(app, 'main/AndroidManifest.xml');
  let manifest = readFileSync(manifestPath, 'utf8');
  const permission = 'android.permission.FOREGROUND_SERVICE';
  if (!manifest.includes(`android:name="${permission}"`))
    manifest = manifest.replace('<application', `<uses-permission android:name="${permission}" />\n    <application`);
  if (!manifest.includes('android:name=".OAuthReturnService"')) {
    if (!manifest.includes('</application>')) throw new Error('Android manifest has no service seam');
    manifest = manifest.replace('</application>', `    <service android:name=".OAuthReturnService" android:exported="false" android:foregroundServiceType="shortService" />
    </application>`);
  }
  writeFileSync(manifestPath, manifest);
}
