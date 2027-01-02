import { readFileSync } from 'node:fs';
import { createVisClient } from '../../sdk/index.ts';
const { options, requests, sessions } = JSON.parse(readFileSync(0, 'utf8'));
const client = createVisClient(options);
const results = [];
for (const [i, { name, args, kwargs }] of requests.entries()) {
  const { tools } = client.session(sessions[i]);
  const method = name.split('.').reduce((obj, part) => obj?.[part], tools);
  try {
    results.push(await (args.length ? tools.call(name, args, kwargs) : method(kwargs)));
  } catch (error) {
    results.push(error.status ? { status: error.status, code: error.code } : { failure: error.message });
  }
}
console.log(JSON.stringify(results));
