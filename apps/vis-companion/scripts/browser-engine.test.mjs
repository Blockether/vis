import {spawnSync} from 'node:child_process';
import {mkdtempSync, readdirSync, rmSync} from 'node:fs';
import {tmpdir} from 'node:os';
import {join} from 'node:path';
import {fileURLToPath} from 'node:url';
import {expect, it} from 'vitest';

it.runIf(process.platform === 'darwin')('does not open a second WebKit store for a gateway X tab', () => {
  const root = mkdtempSync(join(tmpdir(), 'vis-browser-test-'));
  try {
    const commands = [
      {operation:'open', page:{id:'a',profile:'Default',engine:'webkit'}},
      {operation:'switch', previous:'a', page:{id:'b',profile:'X',engine:'webkit'}},
      {operation:'close', tab:'b'},
    ];
    const result = spawnSync(process.execPath,[fileURLToPath(new URL('./browser-engine.mjs',import.meta.url)),root],
      {input:commands.map(x => JSON.stringify(x)).join('\n')+'\n',encoding:'utf8',timeout:20000});
    expect(result.status).toBe(0);
    expect(result.stdout.trim().split('\n').map(line=>JSON.parse(line).status)).toEqual(['success','success','success']);
    expect(readdirSync(root)).toEqual([]);
  } finally { rmSync(root,{recursive:true,force:true}); }
}, 25000);

it('only ranks public X articles from the requested search', async () => {
  const {safariPosts} = await import('./safari-x.mjs');
  const article = (id,extra='') => `<article data-testid="tweet">
    <a href="/tester/status/${id}"><time datetime="${new Date().toISOString()}"></time></a>
    <div data-testid="tweetText" lang="pl">AI w kodzie</div>
    <button data-testid="like" aria-label="1,245 Likes. Like"></button>${extra}</article>`;
  const html = article(1)+article(2,'<i data-testid="icon-lock"></i>')+
    article(3,'<i data-testid="placementTracking"></i>')+article(4).replace('lang="pl"','lang="en"');
  expect(safariPosts([html,''])).toEqual([expect.objectContaining({
    url:'https://x.com/tester/status/1',likes:'1245',lang:'PL',summary:'“AI w kodzie”'
  })]);
});

it('uses the post ID and labels translated previews on semantic X pages', async () => {
  const {safariPosts} = await import('./safari-x.mjs');
  const id = BigInt(Date.now()-1288834974657) << 22n;
  const html = `<article role="none"><a href="/example/status/${id}">2h</a>
    <button aria-label="About automatic translation"></button>
    <div dir="auto"><span>AI tools</span></div>
    <div role="group" aria-label="10 replies, 1,142 likes"><button aria-label="1 Likes. Like"></button></div></article>`;
  expect(safariPosts([html,''])).toMatchObject([{lang:'PL',likes:'1142',summary:'“[X translation] AI tools”'}]);
});

it('never attributes a quoted post or the next ad to the enclosing post', async () => {
  const {articleMarkup} = await import('./safari-x.mjs');
  const post = '<article role="none">post<article role="none">quote</article>likes</article>';
  expect(articleMarkup('<script>private</script>'+post+'<article>ad</article>'))
    .toEqual(['<article role="none">postlikes</article>']);
});

it('retains the rest of a standard post and removes the X expansion control', async () => {
  const {safariPosts} = await import('./safari-x.mjs');
  const text = 'AI honeypot ' + 'tests '.repeat(27) + 'fake secrets';
  const page = `<article data-testid="tweet">
    <a href="/tester/status/100"><time datetime="${new Date().toISOString()}"></time></a>
    <div data-testid="tweetText" lang="en">${text}<button>Show more</button></div>
    <button data-testid="like" aria-label="142 Likes. Like"></button></article>`;
  expect(safariPosts(['',page])).toMatchObject([{summary:'“'+text+'…”',title:expect.stringMatching(/agent/)}]);
});
