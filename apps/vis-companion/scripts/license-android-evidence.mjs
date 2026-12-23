// Write digest-bound Android license evidence from the collected graph.
//   node scripts/license-android-evidence.mjs GRADLE_JSON EVIDENCE_JSON
// Artifacts that need a review or a decision are printed and left out, so
// license-check.mjs still refuses them. Collect the graph as described there.
import { spawnSync } from 'node:child_process';
import { mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { checkNpm, digest, permitted, pomLicense, projectPackage } from './license-check.mjs';

const github = 'https://raw.githubusercontent.com';
const central = 'https://repo1.maven.org/maven2';
const own = (value, key) => Object.hasOwn(value, key);

// Artifacts whose POM does not name the terms exactly, or whose members need
// their own license. A review holds only for these bytes. Members are matched by prefix.
const reviews = {
  'androidx.camera:camera-core:1.5.1': {
    sha256: 'c6be2ce104005b18d3e777b632d542ffc23549a35e498a294f461b2e2fc03217',
    // The BSD license is for libyuv.
    source: 'https://chromium.googlesource.com/libyuv/libyuv/+/refs/heads/main/README.chromium',
    members: { 'jni/': 'Apache-2.0 AND BSD-3-Clause' },
  },
  // Its Java sources and annotations include the Chromium boundary interfaces.
  'androidx.webkit:webkit:1.14.0': {
    sha256: '265604786ea1c9679e3f860f7f13072375c141f46db9092ed8ef5ecd599a516d',
    license: 'Apache-2.0 AND BSD-3-Clause',
    source: 'https://chromium.googlesource.com/chromium/src/+/refs/heads/main/LICENSE',
    members: { 'annotations.zip': 'Apache-2.0 AND BSD-3-Clause' },
  },
  // These native libraries export only the JNI functions of their own AndroidX library.
  'androidx.datastore:datastore-core-android:1.1.7': {
    sha256: 'adca1d7cde73406fcca2a0eeabac63459adc9d1fe201b79ba08711fa2e331984',
    members: { 'jni/': 'Apache-2.0' },
  },
  'androidx.graphics:graphics-path:1.0.1': {
    sha256: '8ca4032b6d79b351f0b59ad4b580eddbb9423e1652f7c958830687f1eee2ec03',
    members: { 'jni/': 'Apache-2.0' },
  },
  // repackaged.jar holds only FlatBuffers classes.
  'androidx.emoji2:emoji2:1.4.0': {
    sha256: '433febd3434a45667176c76a64f3f205ca6335a6b544c5b5d57f25a38a375242',
    members: { 'libs/repackaged.jar': 'Apache-2.0' },
  },
  // The inspector holds only AndroidX and Kotlin (Apache-2.0) and Protocol Buffers (BSD-3-Clause)
  // classes. Its native library exports one JNI function of the inspector.
  'androidx.compose.ui:ui-android:1.8.2': {
    sha256: '7b2e0aff2b575004536e9c7634b51868545d4873e4627432878835b0a7e56851',
    source: 'https://github.com/protocolbuffers/protobuf/blob/main/LICENSE',
    members: {
      'inspector.jar!/lib/': 'Apache-2.0',
      'inspector.jar': 'Apache-2.0 AND BSD-3-Clause',
    },
  },
  // The parent POM states the license.
  'com.google.guava:listenablefuture:1.0': {
    sha256: 'e4ad7607e5c0477c6f890ef26a49cb8d1bb4dffb650bab4502afee64644e3069',
    source: `${central}/com/google/guava/guava-parent/26.0-android/guava-parent-26.0-android.pom`,
  },
  'com.google.zxing:core:3.5.3': {
    sha256: '8d8064c1636fdaef7189dd9055c7d59950a8940a12f2293956446ec3c109fd82',
    source: `${central}/com/google/zxing/zxing-parent/3.5.3/zxing-parent-3.5.3.pom`,
  },
  'com.google.auto.value:auto-value-annotations:1.6.3': {
    sha256: '0e951fee8c31f60270bc46553a8586001b7b93dbb12aec06373aa99a150392c0',
    source: `${central}/com/google/auto/auto-parent/7/auto-parent-7.pom`,
  },
  'io.ionic.libs:ionbarcode-android:2.1.1': {
    sha256: '2943f440665dffa2a23cd8fbc7e34b48697e24e31037fd778f6e969364fe9c91',
    source: `${github}/OutSystems/OSBarcodeLib-Android/2.1.1/LICENSE`,
  },
  'io.ionic.libs:ioncamera-android:1.0.2': {
    sha256: '2ca4ba936dc7d250778e9128c523a04fcd7be062340b7e0d7dd585cdb7d4f9f2',
    source: `${github}/ionic-team/ion-android-camera/1.0.2/LICENSE`,
  },
  'io.ionic.libs:ionfilesystem-android:1.1.1': {
    sha256: 'eea4a3a717bb46753467e25ada86e5340dda0ab394c9842c9295677b3deb67e1',
    source: `${github}/ionic-team/ion-android-filesystem/1.1.1/LICENSE`,
  },
};

const google = /^(androidx\.|com\.google\.(android|firebase|mlkit)[.:])/;
export function pomUrl(id) {
  const [group, name, version] = id.split(':');
  const root = google.test(id) ? 'https://dl.google.com/dl/android/maven2' : central;
  return `${root}/${group.replaceAll('.', '/')}/${name}/${version}/${name}-${version}.pom`;
}

function unzip(args, encoding) {
  const result = spawnSync('unzip', args, { encoding, maxBuffer: 256 * 1024 * 1024 });
  if (result.error) throw result.error;
  if (result.status !== 0) throw new Error(`unzip failed (${result.status}): ${args.join(' ')}`);
  return result.stdout;
}

/** True when a lint or annotation archive holds only code of the artifact's own project. */
export function ownMember(id, archive, member) {
  if (!['lint.jar', 'annotations.zip'].includes(member)) return false;
  const group = id.split(':')[0];
  const prefix = group.startsWith('androidx.') ? 'androidx/' : `${group.replaceAll('.', '/')}/`;
  const dir = mkdtempSync(join(tmpdir(), 'vis-license-android-'));
  try {
    const file = join(dir, 'member.zip');
    writeFileSync(file, unzip(['-p', archive, member]));
    const names = unzip(['-Z1', file], 'utf8').split('\n').filter((name) => name && !name.endsWith('/') && !name.startsWith('META-INF/'));
    return names.length > 0 && names.every((name) => name.startsWith(prefix));
  } finally {
    rmSync(dir, { recursive: true, force: true });
  }
}

export function androidEvidence(graph, { root, packages }, reviewed = reviews) {
  const evidence = {};
  const open = [];
  const licenses = new Map(graph.modules.map((module) => [module.id, module.licenses]));
  for (const { id, name, path, sha256, embedded } of graph.artifacts) {
    if (digest(path) !== sha256) throw new Error(`${id}/${name}: artifact changed since graph collection`);
    const review = own(reviewed, id) && reviewed[id].sha256 === sha256 ? reviewed[id] : {};
    const license = review.license ?? pomLicense(id, licenses.get(id));
    if (!permitted(license)) {
      open.push(`${id}/${name}: ${license || 'no license'}`);
      continue;
    }
    const item = { sha256, license, source: review.source ?? pomUrl(id), embedded: {} };
    for (const [member, hash] of Object.entries(embedded)) {
      const prefix = Object.keys(review.members ?? {}).find((key) => member.startsWith(key));
      const terms = prefix ? review.members[prefix] : ownMember(id, path, member) ? license : undefined;
      if (terms && permitted(terms)) item.embedded[member] = { sha256: hash, license: terms };
      else open.push(`${id}/${name}!/${member}: needs review`);
    }
    (evidence[id] ??= {})[name] = item;
  }
  for (const project of graph.projects) {
    const path = projectPackage(root, project);
    const lock = path && own(packages, path) ? packages[path] : undefined;
    if (lock?.integrity && permitted(lock.license)) evidence[project.id] = { package: path, integrity: lock.integrity, license: lock.license };
    else open.push(`${project.id}: ${lock?.license || 'unknown project'}`);
  }
  const sorted = Object.fromEntries(Object.entries(evidence).sort(([a], [b]) => (a < b ? -1 : 1)));
  return { evidence: sorted, open: open.sort() };
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const root = resolve(import.meta.dirname, '..');
  const [input, output] = process.argv.slice(2);
  if (!input || !output) throw new Error('Usage: license-android-evidence.mjs GRADLE_JSON EVIDENCE_JSON');
  const { evidence, open } = androidEvidence(JSON.parse(readFileSync(input, 'utf8')), { root, packages: checkNpm(root).packages });
  writeFileSync(output, `${JSON.stringify(evidence, null, 2)}\n`);
  console.log([`${Object.keys(evidence).length} components with evidence; ${open.length} left out:`, ...open].join('\n'));
}
