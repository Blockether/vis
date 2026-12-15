import { handle } from '../src/index';
import type { Env } from '../src/types';

export default {
  fetch(request: Request, env: Env) {
    return handle(request, env, {
      now: Date.now,
      async fetch(url, init) {
        // Exercise workerd's request validation without contacting Apple.
        const post = new Request(url, init);
        return new Response(null, { status: post.redirect === 'manual' ? 200 : 403 });
      },
    });
  },
};
