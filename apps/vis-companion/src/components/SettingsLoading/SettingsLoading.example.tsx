import { Example } from '@/design/Example';
import { SettingsLoading } from './SettingsLoading';

export const group = 'Settings';

const frame = 'settings-view w-full min-w-0 border border-edge';

export default function SettingsLoadingExample() {
  return (
    <Example component="SettingsLoading" summary="A settings page while it loads.">
      <div className={frame}><SettingsLoading /></div>
    </Example>
  );
}
