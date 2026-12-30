import { Text } from '@/components/Text/Text';

function licenceLinks(notice?: string | null, source?: string | null, licenceUrl?: string | null) {
  const links = new Map<string, URL>();
  const addLink = (address: string) => {
    try {
      const url = new URL(address);
      if (url.protocol !== 'https:' && url.protocol !== 'http:') return false;
      links.set(url.href, url);
      return url.href;
    } catch {
      return false;
    }
  };
  const primaryLink = licenceUrl && addLink(licenceUrl);
  const description = notice?.replace(/https?:\/\/[^\s<>"']+/gi, (address) => (
    addLink(address.replace(/[),.;!?]+$/, '')) ? '' : address
  )).replace(/ {2,}/g, ' ').trim();
  // The notice may link to the licence itself. Prefer it to the repository URL.
  if (links.size === 0 && source) addLink(source);
  return { description, links: [...links.values()], primaryLink };
}

export function LicenceNotice({ notice, licence, source, licenceUrl }: {
  notice?: string | null;
  licence?: string | null;
  source?: string | null;
  licenceUrl?: string | null;
}) {
  const { description, links, primaryLink } = licenceLinks(notice, source, licenceUrl);
  return (
    <div className="space-y-(--layout-xs)">
      {description && <Text as="p" variant="description">{description}</Text>}
      {links.length === 0 && licence && <Text as="p" variant="section">{licence}</Text>}
      {links.map((url) => (
        <p key={url.href}>
          <a className="text-accent-ink underline underline-offset-2" href={url.href} target="_blank" rel="noopener noreferrer">
            <Text variant="description" ink="inherit">
              {url.href === primaryLink || links.length === 1 ? licence || 'Read the source and licence' : url.hostname}
            </Text>
          </a>
        </p>
      ))}
    </div>
  );
}
