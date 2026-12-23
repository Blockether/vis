import { normalizeBase } from '../lib/gateway';
import { openPeople } from '../lib/identity-attach';
import { pinnedGateway } from '../lib/identity-client';
import { Button } from './ui/button';

/** Only for the gateway that serves this page, in a browser that has joined or claimed it. */
export function PeopleButton({ url }: { url: string }) {
  if (normalizeBase(url) !== location.origin || !pinnedGateway()) return null;
  return <Button variant="ghost" onClick={openPeople}>People</Button>;
}
