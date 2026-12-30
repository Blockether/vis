import { SettingsDisclosure } from '@/components/SettingsDisclosure/SettingsDisclosure';

function modelCount(count: number | undefined, failed: boolean) {
  if (failed) return 'Unavailable';
  if (count === undefined) return 'Checking…';
  return count === 1 ? '1 model' : `${count} models`;
}

export function ModelDisclosure({ count, failed, ...props }: Omit<Parameters<typeof SettingsDisclosure>[0], 'value'> & {
  count?: number;
  failed: boolean;
}) {
  return <SettingsDisclosure {...props} value={modelCount(count, failed)} />;
}
