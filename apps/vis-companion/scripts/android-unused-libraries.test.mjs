import { expect, test } from 'vitest';
import { excludeUnusedLibraries } from './android-unused-libraries.mjs';

const scaffold = `android {
    dependenciesInfo {}
}

dependencies {
    testImplementation "junit:junit:$junitVersion"
}
`;

test('excludes the unused libraries only from the app runtime', () => {
  const gradle = excludeUnusedLibraries(scaffold);
  expect(gradle).toMatch(/in \['debugRuntimeClasspath', 'releaseRuntimeClasspath'\] \}\.configureEach \{\n {4}exclude group: 'junit'\n {4}exclude group: 'org\.hamcrest'\n {4}exclude group: 'com\.google\.mlkit'\n\}\n\ndependencies \{/);
  expect(gradle).toContain('testImplementation "junit:junit:$junitVersion"');
  expect(excludeUnusedLibraries(gradle)).toBe(gradle);
});

test('replaces the block of an older run', () => {
  const gradle = excludeUnusedLibraries(scaffold);
  expect(excludeUnusedLibraries(gradle.replace("    exclude group: 'com.google.mlkit'\n", ''))).toBe(gradle);
});

test('refuses a scaffold without a dependencies block', () => {
  expect(() => excludeUnusedLibraries('android {}')).toThrow(/no dependencies block/);
});
