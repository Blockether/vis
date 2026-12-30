import { useEffect, useState } from 'react';
import { Text } from '@/components/Text/Text';

/** How long a gateway may take to answer before its settings show a loading panel. */
const LOADING_DELAY_MS = 400;

/**
 * The one line that stands for settings that have not arrived yet. A gateway that
 * answers within one beat shows no loading line, and no section stands half built.
 */
export function SettingsLoading() {
  const [isShown, setIsShown] = useState(false);
  useEffect(() => {
    const id = window.setTimeout(() => setIsShown(true), LOADING_DELAY_MS);
    return () => window.clearTimeout(id);
  }, []);
  if (!isShown) return null;
  return (
    <Text as="p" variant="description" role="status" aria-label="Loading settings" className="px-(--layout-gutter) py-(--layout-lg) text-center">
      Loading settings…
    </Text>
  );
}
