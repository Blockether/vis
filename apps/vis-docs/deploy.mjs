import { readFileSync, writeFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { verifyHTTPS } from '../../scripts/cloudflare-https.mjs';

function docsOrigin(hostname) {
  if (
    typeof hostname !== 'string' ||
    hostname.length > 253 ||
    !/^(?:[a-z0-9](?:[a-z0-9-]{0,61}[a-z0-9])?\.)+[a-z](?:[a-z0-9-]{0,61}[a-z0-9])?$/.test(hostname)
  )
    throw new Error('Configure DOCS_HOSTNAME as a public hostname without scheme, port or path');
  return new URL('https://' + hostname);
}
export function deploymentConfig(base, env) {
  const hostname = docsOrigin(env.DOCS_HOSTNAME).hostname;
  return {
    ...base,
    workers_dev: false,
    routes: [{ pattern: hostname, custom_domain: true }],
  };
}

export async function verifyDeployment(hostname) {
  const origin = docsOrigin(hostname);
  for (let attempt = 0; attempt < 8; attempt++) {
    try {
      for (const [path, marker] of [
        ['/', 'data-index="assets/search.json"'],
        ['/quickstart.html', 'Quickstart'],
        ['/assets/search.json', '"pages"'],
        ['/python-sdk-api/blockether/vis.html', 'id="Client"'],
        ['/python-sdk-api/search.js', 'pdocSearch'],
        ['/assets/theme.css', ':root'],
        ['/assets/prism.min.js', 'Prism'],
        ['/robots.txt', 'Sitemap:'],
        ['/sitemap.xml', '<sitemapindex'],
        ['/sitemap-docs.xml', '<urlset'],
        ['/sitemap-python-sdk.xml', '<urlset'],
        ['/llms.txt', '## Documentation'],
        ['/llms-full.txt', '# Vis documentation'],
        ['/quickstart.md', '# Quickstart'],
        ['/vis.webmanifest', '"icons"'],
        ['/schema/view.json', '"title": "View contract"'],
        ['/oauth/mcp-client.json', '"token_endpoint_auth_method": "none"'],
      ]) {
        const response = await fetch(new URL(path, origin), {
          signal: AbortSignal.timeout(20000),
          redirect: 'error',
        });
        const content = await response.text();
        if (!response.ok || !content.includes(marker)) throw new Error('Public site is not ready');
      }
      for (const path of [
        '/favicon.ico',
        '/vis-cut.ico',
        '/vis-cut-16.png',
        '/vis-cut-32.png',
        '/vis-cut-48.png',
        '/vis-cut-180.png',
        '/vis-icon-192.png',
        '/vis-icon-512.png',
        '/assets/social-preview.png',
      ]) {
        const response = await fetch(new URL(path, origin), {
          signal: AbortSignal.timeout(20000),
          redirect: 'error',
        });
        const bytes = new Uint8Array(await response.arrayBuffer());
        const signature = path.endsWith('.ico') ? [0, 0, 1, 0] : [137, 80, 78, 71, 13, 10, 26, 10];
        if (!response.ok || !signature.every((byte, index) => bytes[index] === byte))
          throw new Error('Site icons are not ready');
      }
      await verifyHTTPS(origin, [
        '/',
        '/quickstart.html',
        '/python-sdk-api/blockether/vis.html',
        '/assets/theme.css',
        '/assets/a%2Fb?check=1&value=x%2Fy',
      ]);
      return;
    } catch {
      if (attempt === 7)
        throw new Error(
          'Deployed docs, assets and HTTPS redirect verification failed after 8 attempts',
        );
      await new Promise((resolve) => setTimeout(resolve, 5000));
    }
  }
}

if (process.argv[1] === fileURLToPath(import.meta.url)) {
  if (process.argv[2] === '--verify') {
    await verifyDeployment(process.env.DOCS_HOSTNAME);
    console.log('Deployed documentation and assets verified');
  } else {
    const base = JSON.parse(readFileSync(new URL('./wrangler.jsonc', import.meta.url), 'utf8'));
    writeFileSync(
      new URL('./.deployment.json', import.meta.url),
      JSON.stringify(deploymentConfig(base, process.env), null, 2),
    );
  }
}
