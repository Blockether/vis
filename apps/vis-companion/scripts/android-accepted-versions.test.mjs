import { expect, test } from 'vitest';
import { excludeUnusedLibraries } from './android-unused-libraries.mjs';
import { acceptedTerms, pinAcceptedVersions } from './android-accepted-versions.mjs';

const scaffold = `android {
}

dependencies {
    implementation "a:b:1"
}
`;

test('pins each accepted version once', () => {
  const gradle = pinAcceptedVersions(scaffold);
  for (const id of Object.keys(acceptedTerms)) expect(gradle.split(`implementation '${id}'\n`)).toHaveLength(2);
  expect(gradle).toContain('dependencies {\n    implementation "a:b:1"\n}');
  expect(pinAcceptedVersions(gradle)).toBe(gradle);
  const prepared = pinAcceptedVersions(excludeUnusedLibraries(scaffold));
  expect(pinAcceptedVersions(excludeUnusedLibraries(prepared))).toBe(prepared);
});

test('replaces the pins of an older run', () => {
  const gradle = pinAcceptedVersions(scaffold, { 'g:n:2': {} });
  expect(pinAcceptedVersions(pinAcceptedVersions(scaffold, { 'g:n:1': {}, 'g:m:1': {} }), { 'g:n:2': {} })).toBe(gradle);
});

test('refuses a scaffold without a dependencies block', () => {
  expect(() => pinAcceptedVersions('android {}')).toThrow(/no dependencies block/);
});
