import { expect, test } from 'vitest';
import { excludeTestLibraries } from './android-test-libraries.mjs';

const scaffold = `android {
    dependenciesInfo {}
}

dependencies {
    testImplementation "junit:junit:$junitVersion"
}
`;

test('excludes the test libraries only from the app runtime', () => {
  const gradle = excludeTestLibraries(scaffold);
  expect(gradle).toMatch(/in \['debugRuntimeClasspath', 'releaseRuntimeClasspath'\] \}\.configureEach \{\n {4}exclude group: 'junit'\n {4}exclude group: 'org\.hamcrest'\n\}\n\ndependencies \{/);
  expect(gradle).toContain('testImplementation "junit:junit:$junitVersion"');
  expect(excludeTestLibraries(gradle)).toBe(gradle);
});

test('refuses a scaffold without a dependencies block', () => {
  expect(() => excludeTestLibraries('android {}')).toThrow(/no dependencies block/);
});
