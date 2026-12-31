import { afterEach, expect, test, vi } from 'vitest';
import { readFileSync } from 'node:fs';
import { deploymentConfig, verifyDeployment } from './deploy.mjs';
const base = JSON.parse(readFileSync('wrangler.jsonc', 'utf8'));
const env = { DOCS_HOSTNAME: 'gateway.example.com' };
test('deployment needs only a hostname and serves static assets without a worker or storage', () => {
  const config = deploymentConfig(base, { ...env, CLOUDFLARE_API_TOKEN: 'private-deploy-canary' });
  expect(config).toEqual({
    $schema: 'node_modules/wrangler/config-schema.json',
    name: 'vis-docs',
    compatibility_date: base.compatibility_date,
    send_metrics: false,
    preview_urls: false,
    workers_dev: false,
    routes: [{ pattern: 'gateway.example.com', custom_domain: true }],
    assets: { directory: './dist', html_handling: 'none' },
  });
});
const paths = [
  '/',
  '/quickstart.html',
  '/assets/search.json',
  '/python-sdk-api/blockether/vis.html',
  '/python-sdk-api/search.js',
  '/assets/theme.css',
  '/assets/prism.min.js',
  '/robots.txt',
  '/sitemap.xml',
  '/sitemap-docs.xml',
  '/sitemap-python-sdk.xml',
  '/llms.txt',
  '/llms-full.txt',
  '/quickstart.md',
  '/vis.webmanifest',
  '/schema/view.json',
  '/oauth/mcp-client.json',
  '/favicon.ico',
  '/vis-cut.ico',
  '/vis-cut-16.png',
  '/vis-cut-32.png',
  '/vis-cut-48.png',
  '/vis-cut-180.png',
  '/vis-icon-192.png',
  '/vis-icon-512.png',
  '/assets/social-preview.png',
];
const redirectPaths = [
  '/',
  '/quickstart.html',
  '/python-sdk-api/blockether/vis.html',
  '/assets/theme.css',
  '/assets/a%2Fb?check=1&value=x%2Fy',
];
function verificationResponse(value) {
  const url = new URL(value);
  if (url.protocol === 'http:') {
    url.protocol = 'https:';
    return new Response(null, { status: 308, headers: { location: url.href } });
  }
  return deployedResponse(url.pathname);
}
function deployedResponse(path) {
  if (paths.includes(path)) return new Response(readFileSync(path === '/' ? 'dist/index.html' : 'dist' + path));
  throw new Error('Unexpected verification path');
}
afterEach(() => {
  vi.useRealTimers();
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});
test('deployment checks HTTPS content and exact HTTP redirects for manual, SDK and assets', async () => {
  const fetch = vi.fn(async (value, options) => {
    const url = new URL(value);
    expect(url.hostname).toBe('gateway.example.com');
    expect(options.redirect).toBe(url.protocol === 'https:' ? 'error' : 'manual');
    return verificationResponse(url);
  });
  vi.stubGlobal('fetch', fetch);
  await verifyDeployment('gateway.example.com');
  expect(
    fetch.mock.calls.filter(([url]) => url.protocol === 'https:').map(([url]) => url.pathname),
  ).toEqual(paths);
  expect(
    fetch.mock.calls
      .filter(([url]) => url.protocol === 'http:')
      .map(([url, options]) => [url.pathname + url.search, options.method]),
  ).toEqual(
    redirectPaths.flatMap((path) => [
      [path, 'GET'],
      [path, 'HEAD'],
    ]),
  );
});
test('deployment retries a connection failure without logging response data', async () => {
  vi.useFakeTimers();
  const fetch = vi
    .fn()
    .mockRejectedValueOnce(new Error('Connection unavailable'))
    .mockImplementation(async (url) => verificationResponse(url));
  vi.stubGlobal('fetch', fetch);
  const assertion = expect(verifyDeployment('gateway.example.com')).resolves.toBeUndefined();
  await Promise.all([vi.runAllTimersAsync(), assertion]);
  expect(fetch).toHaveBeenCalledTimes(paths.length + redirectPaths.length * 2 + 1);
});
test.each(paths)('deployment checks remain bounded when %s is broken', async (broken) => {
  vi.useFakeTimers();
  const fetch = vi.fn(async (url) =>
    new URL(url).pathname === broken
      ? new Response('Wrong deployment')
      : deployedResponse(new URL(url).pathname),
  );
  vi.stubGlobal('fetch', fetch);
  const assertion = expect(verifyDeployment('gateway.example.com')).rejects.toThrow(
    'after 8 attempts',
  );
  await vi.runAllTimersAsync();
  await assertion;
  expect(fetch.mock.calls.filter(([url]) => new URL(url).pathname === broken)).toHaveLength(8);
});
test('deployment rejects HTTP success without an HTTPS redirect', async () => {
  // Regression: the HTTPS deployment was healthy while HTTP still served content.
  vi.useFakeTimers();
  const fetch = vi.fn(async (url) => deployedResponse(new URL(url).pathname));
  vi.stubGlobal('fetch', fetch);
  const assertion = expect(verifyDeployment('gateway.example.com')).rejects.toThrow(
    'after 8 attempts',
  );
  await Promise.all([vi.runAllTimersAsync(), assertion]);
  expect(fetch.mock.calls.filter(([url]) => url.protocol === 'http:')).toHaveLength(8);
});
test('deployment retries until the HTTP redirect has propagated', async () => {
  vi.useFakeTimers();
  let httpRequests = 0;
  const fetch = vi.fn(async (url) =>
    url.protocol === 'http:' && httpRequests++ === 0
      ? new Response('Not ready')
      : verificationResponse(url),
  );
  vi.stubGlobal('fetch', fetch);
  const assertion = expect(verifyDeployment('gateway.example.com')).resolves.toBeUndefined();
  await Promise.all([vi.runAllTimersAsync(), assertion]);
  expect(httpRequests).toBe(redirectPaths.length * 2 + 1);
});
test('configuration and verification reject anything other than a public hostname', async () => {
  const fetch = vi.fn();
  vi.stubGlobal('fetch', fetch);
  for (const hostname of [
    '',
    'localhost',
    'https://gateway.example.com',
    'user:password@gateway.example.com',
    'gateway.example.com:443',
    'gateway.example.com/path',
    'gateway.example.com?token=value',
  ]) {
    expect(() => deploymentConfig(base, { ...env, DOCS_HOSTNAME: hostname })).toThrow(
      'DOCS_HOSTNAME',
    );
    await expect(verifyDeployment(hostname)).rejects.toThrow('DOCS_HOSTNAME');
  }
  expect(fetch).not.toHaveBeenCalled();
});
