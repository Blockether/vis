// Module hooks of the Node REPL (core.mjs). Project code is often written for a
// bundler such as Vite: imports without an extension, `./x.js` for `x.ts`,
// tsconfig `paths` aliases, JSX in `.tsx`, and imports of JSON, CSS and assets.
// Node refuses each of these, so these hooks find the file and make it loadable.
// Bun does all of this itself, so only Node installs them.
import fs from 'node:fs';
import path from 'node:path';
import module from 'node:module';
import { fileURLToPath, pathToFileURL } from 'node:url';

const CODE = ['.ts', '.tsx', '.mts', '.cts', '.js', '.jsx', '.mjs', '.cjs', '.json'];
// A `.js` import in TypeScript code names the file that compiles to it.
const SOURCE_OF = { '.js': ['.ts', '.tsx'], '.jsx': ['.tsx'], '.mjs': ['.mts'], '.cjs': ['.cts'] };
const JSX = new Set(['.tsx', '.jsx']);
const TYPESCRIPT = new Set(['.ts', '.mts', '.cts']);
const KNOWN = new Set([...CODE, '.node', '.wasm']);
const STYLE = new Set(['.css', '.scss', '.sass', '.less', '.styl']);
const RETRY = new Set(['ERR_MODULE_NOT_FOUND', 'ERR_UNSUPPORTED_DIR_IMPORT', 'ERR_INVALID_MODULE_SPECIFIER', 'MODULE_NOT_FOUND']);

const isFile = (p) => { try { return fs.statSync(p).isFile(); } catch { return false; } };
const isDir = (p) => { try { return fs.statSync(p).isDirectory(); } catch { return false; } };

/** The file that `base` names the way a bundler finds it, or null. */
function located(base) {
  if (isFile(base)) return base;
  const ext = path.extname(base);
  for (const source of SOURCE_OF[ext] ?? []) {
    const p = base.slice(0, -ext.length) + source;
    if (isFile(p)) return p;
  }
  for (const e of CODE) if (isFile(base + e)) return base + e;
  if (isDir(base)) for (const e of CODE) if (isFile(path.join(base, 'index' + e))) return path.join(base, 'index' + e);
  return null;
}

// JSON with comments and trailing commas, as tsconfig files are written.
function jsonc(text) {
  let out = '';
  for (let i = 0; i < text.length; i++) {
    const c = text[i];
    if (c === '"') {
      const start = i;
      for (i++; i < text.length && text[i] !== '"'; i++) if (text[i] === '\\') i++;
      out += text.slice(start, i + 1);
    } else if (c === '/' && text[i + 1] === '/') {
      while (i < text.length && text[i] !== '\n') i++;
      out += '\n';
    } else if (c === '/' && text[i + 1] === '*') {
      i = text.indexOf('*/', i + 2);
      if (i < 0) break;
      i++;
    } else out += c;
  }
  return JSON.parse(out.replace(/,(\s*[}\]])/g, '$1'));
}

const configs = new Map();
/** The aliases and JSX source of one tsconfig, with those it extends and references. */
function config(file, seen = new Set()) {
  if (configs.has(file)) return configs.get(file);
  const found = { aliases: [], jsxImportSource: null };
  if (seen.has(file) || !isFile(file)) return found;
  seen.add(file);
  let raw;
  try { raw = jsonc(fs.readFileSync(file, 'utf8')); } catch { configs.set(file, found); return found; }
  const dir = path.dirname(file);
  const options = raw.compilerOptions ?? {};
  const base = options.baseUrl ? path.resolve(dir, options.baseUrl) : dir;
  for (const [pattern, targets] of Object.entries(options.paths ?? {})) {
    found.aliases.push({ pattern, targets: targets.map((t) => path.resolve(base, t)) });
  }
  found.jsxImportSource = options.jsxImportSource ?? null;
  const parents = [raw.extends ?? []].flat().map((name) => {
    if (name.startsWith('.') || path.isAbsolute(name)) {
      const p = path.resolve(dir, name);
      return isFile(p) ? p : p + '.json';
    }
    try { return module.createRequire(file).resolve(name); } catch { return null; }
  });
  const refs = (raw.references ?? []).map((r) => {
    const p = path.resolve(dir, r.path);
    return isDir(p) ? path.join(p, 'tsconfig.json') : p;
  });
  for (const other of [...parents, ...refs]) {
    if (!other) continue;
    const more = config(other, seen);
    found.aliases.push(...more.aliases);
    found.jsxImportSource ??= more.jsxImportSource;
  }
  configs.set(file, found);
  return found;
}

/** The nearest file named `name` from `dir` up, or null. */
function nearest(dir, name) {
  for (let d = dir; ; d = path.dirname(d)) {
    const p = path.join(d, name);
    if (isFile(p)) return p;
    if (path.dirname(d) === d) return null;
  }
}

const projectOf = (dir) => config(nearest(dir, 'tsconfig.json') ?? '');

function aliased(specifier, dir) {
  for (const { pattern, targets } of projectOf(dir).aliases) {
    const star = pattern.indexOf('*');
    let rest;
    if (star < 0) {
      if (specifier !== pattern) continue;
      rest = '';
    } else {
      const head = pattern.slice(0, star), tail = pattern.slice(star + 1);
      if (!specifier.startsWith(head) || !specifier.endsWith(tail) || specifier.length < head.length + tail.length) continue;
      rest = specifier.slice(head.length, specifier.length - tail.length);
    }
    for (const t of targets) {
      const hit = located(t.replace('*', rest));
      if (hit) return hit;
    }
  }
  return null;
}

const parentDir = (parentURL) =>
  parentURL?.startsWith('file:') ? path.dirname(fileURLToPath(parentURL)) : process.cwd();

/** The file URL a bundler would find for `specifier`, or null. */
function guessed(specifier, parentURL) {
  const cut = specifier.search(/[?#]/);
  const name = cut < 0 ? specifier : specifier.slice(0, cut);
  const suffix = cut < 0 ? '' : specifier.slice(cut);
  const dir = parentDir(parentURL);
  let hit;
  if (name.startsWith('file:')) hit = located(fileURLToPath(name));
  else if (name.startsWith('./') || name.startsWith('../') || name === '.' || name === '..' || path.isAbsolute(name)) hit = located(path.resolve(dir, name));
  else hit = aliased(name, dir);
  return hit && pathToFileURL(hit).href + suffix;
}

function resolve(specifier, context, nextResolve) {
  try {
    return nextResolve(specifier, context);
  } catch (err) {
    if (!RETRY.has(err?.code)) throw err;
    const url = guessed(specifier, context.parentURL);
    if (!url) throw err;
    return nextResolve(url, context);
  }
}

const packageTypes = new Map();
/** `module` or `commonjs`: how Node reads a `.js` file in `dir`. */
function packageType(dir) {
  if (!packageTypes.has(dir)) {
    const file = nearest(dir, 'package.json');
    let type = 'commonjs';
    try { if (file && JSON.parse(fs.readFileSync(file, 'utf8')).type === 'module') type = 'module'; } catch {}
    packageTypes.set(dir, type);
  }
  return packageTypes.get(dir);
}

function formatOf(file) {
  const ext = path.extname(file);
  if (ext === '.mts' || ext === '.mjs') return 'module';
  if (ext === '.cts' || ext === '.cjs') return 'commonjs';
  return packageType(path.dirname(file));
}

// The project's own compiler: esbuild, else TypeScript. Vis ships neither.
function compiler(file) {
  const req = module.createRequire(file);
  try {
    const esbuild = req('esbuild');
    return (source, format, jsxImportSource) => esbuild.transformSync(source, {
      loader: path.extname(file).slice(1).replace(/^[mc]ts$/, 'ts'),
      format: format === 'commonjs' ? 'cjs' : 'esm',
      jsx: 'automatic',
      ...(jsxImportSource ? { jsxImportSource } : {}),
      sourcefile: file,
      sourcemap: 'inline',
    }).code;
  } catch {}
  try {
    const ts = req('typescript');
    return (source, format, jsxImportSource) => ts.transpileModule(source, {
      fileName: file,
      compilerOptions: {
        module: format === 'commonjs' ? ts.ModuleKind.CommonJS : ts.ModuleKind.ESNext,
        target: ts.ScriptTarget.ES2022,
        jsx: ts.JsxEmit.ReactJSX,
        ...(jsxImportSource ? { jsxImportSource } : {}),
        esModuleInterop: true,
        inlineSourceMap: true,
        inlineSources: true,
      },
    }).outputText;
  } catch {}
  return null;
}

function compiled(file, why) {
  const compile = compiler(file);
  if (!compile) {
    const err = new Error(`${file} ${why}, and the project has neither esbuild nor typescript to compile it. ` +
      'Install one of them in the project, or use Bun.');
    err.code = 'ERR_VIS_NO_COMPILER';
    throw err;
  }
  const format = formatOf(file);
  const source = compile(fs.readFileSync(file, 'utf8'), format, projectOf(path.dirname(file)).jsxImportSource);
  return { format, source, shortCircuit: true };
}

// An import from `import` gets an ES module, one from `require` a CommonJS one.
function exported(value, context) {
  const json = JSON.stringify(value);
  return context.conditions?.includes('require')
    ? { format: 'commonjs', source: `module.exports = ${json};`, shortCircuit: true }
    : { format: 'module', source: `export default ${json};`, shortCircuit: true };
}

function load(url, context, nextLoad) {
  if (!url.startsWith('file:')) return nextLoad(url, context);
  const parsed = new URL(url);
  const file = fileURLToPath(parsed);
  const ext = path.extname(file).toLowerCase();
  if (parsed.searchParams.has('raw')) return exported(fs.readFileSync(file, 'utf8'), context);
  if (parsed.searchParams.has('url')) return exported(file, context);
  if (JSX.has(ext)) return compiled(file, 'has JSX');
  if (ext === '.json' && context.importAttributes?.type !== 'json' && !context.conditions?.includes('require')) {
    return exported(JSON.parse(fs.readFileSync(file, 'utf8')), context);
  }
  if (!KNOWN.has(ext) && ext && isFile(file)) return exported(STYLE.has(ext) ? '' : file, context);
  const loaded = nextLoad(url, context);
  // Node 26 only strips types: an enum, a namespace or a parameter property
  // needs a compiler.
  if (TYPESCRIPT.has(ext) && String(loaded.format).endsWith('-typescript') && !file.includes(`${path.sep}node_modules${path.sep}`)) {
    try {
      module.stripTypeScriptTypes(String(loaded.source));
    } catch (err) {
      if (err?.code === 'ERR_UNSUPPORTED_TYPESCRIPT_SYNTAX') return compiled(file, 'needs a TypeScript transform');
    }
  }
  return loaded;
}

let installed = false;
/** Install the hooks once in this process. Answers whether Node can take them. */
export function installResolver() {
  if (installed) return true;
  if (typeof module.registerHooks !== 'function') return false;
  module.registerHooks({ resolve, load });
  installed = true;
  return true;
}
