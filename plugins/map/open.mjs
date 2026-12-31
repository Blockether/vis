import { pathToFileURL } from 'node:url';

export function opener(file, platform = process.platform) {
  const url = pathToFileURL(file).href;
  switch (platform) {
    case 'darwin': return ['open', url];
    case 'linux': return ['xdg-open', url];
    case 'win32': return ['rundll32.exe', 'url.dll,FileProtocolHandler', url];
    default: throw new Error('Unsupported desktop: ' + platform);
  }
}
