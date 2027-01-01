import { readFileSync } from 'node:fs';
import { createVisClient } from '../../sdk/index.ts';
const [url, sid] = process.argv.slice(2);
const { tools } = createVisClient({ url }).session(sid);
const results = [];
for (const { name, args, kwargs } of JSON.parse(readFileSync(0, 'utf8'))) {
  const method = name.split('.').reduce((obj, part) => obj?.[part], tools);
  try {
    results.push(await (args.length ? tools.get(name)(args, kwargs) : method(kwargs)));
  } catch (error) {
    results.push({ failure: error.message });
  }
}
console.log(JSON.stringify(results));
