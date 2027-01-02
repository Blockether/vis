import { readFileSync } from 'node:fs';
import { createVisClient } from '../../sdk/index.ts';
const { options, requests } = JSON.parse(readFileSync(0, 'utf8'));
const { tools } = createVisClient(options);
const results = [];
for (const { name, args, kwargs } of requests) {
  const method = name.split('.').reduce((obj, part) => obj?.[part], tools);
  try {
    results.push(await (args.length ? tools.call(name, args, kwargs) : method(kwargs)));
  } catch (error) {
    results.push(error.status ? { status: error.status, code: error.code } : { failure: error.message });
  }
}
console.log(JSON.stringify(results));
