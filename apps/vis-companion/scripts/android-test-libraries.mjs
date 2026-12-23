/**
 * Keep JUnit and Hamcrest out of the app. `io.ionic.libs:ioncamera-android` lists JUnit as a
 * runtime dependency, but no class in the app uses it. Unit and device tests have their own
 * classpaths and keep both libraries.
 */
export function excludeTestLibraries(gradle) {
  if (gradle.includes("exclude group: 'junit'")) return gradle;
  const marker = /^dependencies \{$/m;
  if (!marker.test(gradle)) throw new Error('Android build.gradle has no dependencies block');
  return gradle.replace(marker, `configurations.matching { it.name in ['debugRuntimeClasspath', 'releaseRuntimeClasspath'] }.configureEach {
    exclude group: 'junit'
    exclude group: 'org.hamcrest'
}

dependencies {`);
}
