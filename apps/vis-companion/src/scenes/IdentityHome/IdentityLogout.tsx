import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { logoutIdentity } from '@/lib/identity-client';

/** Signing out keeps this browser paired. It does not disconnect providers. */
export function IdentityLogout() {
  const [busy, setBusy] = useState(false);
  return <Button nativeClick variant="outline" className="justify-self-start" disabled={busy}
    onClick={() => {
      setBusy(true);
      void logoutIdentity().then(() => location.reload(), () => setBusy(false));
    }}>{busy ? 'Signing out…' : 'Sign out of Vis'}</Button>;
}
