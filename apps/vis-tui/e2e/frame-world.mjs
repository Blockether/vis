// Extend the recorded stream with 80 deterministic, paged history turns.
import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';

const COUNT = 80;
const PAGE = 10;
const SID = 'c55b6250-1526-4b99-88a5-45eb99d89f51';
const API = `/v1/sessions/${SID}`;

function historyPage(offset) {
  return {
    // Short rows keep the test's anchor unchanged by wrapping on resize.
    turns: Array.from({ length: PAGE }, (_, index) => {
      const position = offset + index + 1;
      const label = String(position).padStart(3, '0');
      return {
        type: 'turn', turn_id: `aec3528b-63ea-413c-af80-${String(position).padStart(12, '0')}`,
        position, status: 'done', request_kind: 'user', request: `History example ${label}`,
        content: [{ type: 'prose', markdown: `History reply ${label}` }],
        created_at: 1796527100000 + position * 100, iterations: [],
      };
    }),
    total: COUNT, offset, has_more: offset > 0,
  };
}

const world = JSON.parse(await readFile(new URL('worlds/turn-stream.json', import.meta.url), 'utf8'));
const tail = historyPage(COUNT - PAGE);
let template;
const cachedRouter = [];
for (const exchange of world.exchanges) {
  const { request, response } = exchange;
  const query = request.query ?? [];
  if (request.path === `${API}/transcript`) {
    response.data = JSON.stringify(tail);
    template = exchange;
  } else if (request.path === API && query.some(([name, value]) => name === 'include' && value.includes('resume,queued,transcript'))) {
    const body = JSON.parse(response.data);
    response.data = JSON.stringify({ ...body, transcript: tail, turn_count: COUNT });
  } else if (request.path === '/v1/router' && query.some(([name, value]) => name === 'context_session_id' && value === SID)) {
    cachedRouter.push({ request: { ...request, query: query.filter(([name]) => name !== 'probe') }, response });
  } else if (response.type === 'sse') {
    for (const chunk of response.chunks) {
      if (!chunk.data.startsWith('data: ')) continue;
      const frame = JSON.parse(chunk.data.slice(6));
      if (frame.type === 'turn.started') chunk.data = `data: ${JSON.stringify({ ...frame, position: COUNT + 1 })}\n`;
    }
  }
}
assert(template, 'turn-stream recording has no transcript response');
for (let offset = 0; offset < COUNT - PAGE; offset += PAGE) {
  world.exchanges.push({
    request: { ...template.request, query: [...template.request.query, ['offset', String(offset)]] },
    response: { ...template.response, data: JSON.stringify(historyPage(offset)) },
  });
}
world.exchanges.push(...cachedRouter);
process.stdout.write(JSON.stringify(world));
