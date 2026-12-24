import { readFileSync } from 'node:fs';
import { expect, it } from 'vitest';

const read = (file) => readFileSync(new URL(file, import.meta.url), 'utf8');

it('ships both mobile builds after tag promotion, never on a dry run', () => {
  const workflow = read('../../../.github/workflows/release.yml');
  const job = workflow.split(/^ {2}[\w-]+:\s*$/m).find((part) =>
    part.includes('uses: ./.github/workflows/mobile-release.yml'),
  );
  expect(job).toBeDefined();
  expect(job).toContain('needs: promote');
  expect(job).toContain("!cancelled() && needs.promote.result == 'success'");
  expect(job).toContain("github.event_name == 'push'");
  expect(job).toContain('contents: write');
  expect(job).toContain('secrets: inherit');
  expect(job).toContain('require_complete: true');
});

it('checks the actual dist before Capacitor copies it, including with --skip-web', () => {
  for (const platform of ['android', 'ios']) {
    const script = read(`./${platform}-release.mjs`);
    expect(script).toMatch(new RegExp(
      `else console\\.log[^\\n]+--skip-web[^\\n]+[\\s\\S]+license-check\\.mjs', 'dist'[\\s\\S]+` +
      `cap', 'add', '${platform}'[\\s\\S]+cap', 'sync', '${platform}'`,
    ));
  }
  const workflow = read('../../../.github/workflows/android-companion.yml');
  expect(workflow).toMatch(/npm run build[\s\S]+license-check\.mjs dist[\s\S]+npx cap add android/);
});

it('gates debug APKs and release bundles on different Android runtime graphs', () => {
  const workflow = read('../../../.github/workflows/android-companion.yml');
  const release = read('./android-release.mjs');
  const init = read('./android-package.init.gradle');
  expect(workflow).toMatch(/android-package\.init\.gradle[\s\S]+visPackageVariant=debug[\s\S]+:app:assembleDebug/);
  expect(release).toMatch(/android-package\.init\.gradle[\s\S]+visPackageVariant=release[\s\S]+:app:bundleRelease/);
  expect(init).toContain("debug: [graph: 'visDebugLicenseGraph', entry: 'assembleDebug', pack: 'packageDebug']");
  expect(init).toContain("release: [graph: 'visLicenseGraph', entry: 'bundleRelease', pack: 'packageReleaseBundle']");
  expect(init).toMatch(/dependsOn\(selected\.graph\)[\s\S]+license-check\.mjs[\s\S]+dependsOn\(check\)/);
});

it('uses the screened Swift checkout directory and forbids re-resolution for the archive', () => {
  const script = read('./ios-release.mjs');
  expect(script).toMatch(/\.\.\.packageArgs, '-resolvePackageDependencies'[\s\S]+license-check\.mjs[\s\S]+Package\.resolved[\s\S]+join\(sourcePackages, 'checkouts'\)/);
  expect(script).toMatch(/const archiveArgs = \[\s*\.\.\.projectArgs,\s*\.\.\.packageArgs,\s*'-disableAutomaticPackageResolution',\s*'-onlyUsePackageVersionsFromResolvedFile'/);
});
