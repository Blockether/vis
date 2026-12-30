import { plugins } from './catalog.generated.ts';

// One request per invocation. Resolve ids only against the bundled registry.
try {
  let text = '';
  process.stdin.setEncoding('utf8');
  for await (const chunk of process.stdin) text += chunk;
  const input: unknown = JSON.parse(text);
  if (typeof input !== 'object' || !input || !('id' in input)) throw new Error('Missing plugin id.');
  const plugin = plugins.find(candidate => candidate.manifest.id === input.id);
  if (!plugin) throw new Error('Unknown plugin or invalid request.');
  process.stdout.write(JSON.stringify(plugin.invoke(input)));
} catch (error) {
  console.error(error instanceof SyntaxError ? 'Invalid plugin JSON.' : error instanceof Error ? error.message : 'Plugin failed.');
  process.exitCode = 1;
}
