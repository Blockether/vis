import { InlineMarkdown } from '@/components/Markdown/Markdown';
import { TONE_WORD } from '@/lib/view-ink';
import type { ViewBadgeItem } from '@/lib/wire.generated';
import { LineMark } from '@/components/ToneMark/ToneMark';
import { EmptyDetail } from '@/components/EmptyDetail/EmptyDetail';

/** Short labels side by side (`badge`). The mark says the tone; only a failure colours its word. */
export function BadgeRow({ badges }: { badges: ViewBadgeItem[] }) {
  if (badges.length === 0) return <EmptyDetail>no badges yet</EmptyDetail>;
  return (
    <ul data-view-badges className="flex min-w-0 flex-wrap gap-(--layout-compact) face-app type-caption">
      {badges.map(({ tone = 'idle', ...badge }) => (
        <li
          key={badge.id}
          data-badge={badge.id}
          className={`inline-flex min-w-0 items-start gap-(--layout-compact) border px-(--layout-sm) py-(--layout-hairline) ${
            tone === 'error' ? 'border-err text-err' : 'border-edge-strong text-white'
          }`}
        >
          {tone !== 'idle' && <LineMark tone={tone} />}
          <span className="min-w-0 [overflow-wrap:anywhere]">
            <InlineMarkdown>{badge.label}</InlineMarkdown>
          </span>
          {tone !== 'idle' && <span className="sr-only">, {TONE_WORD[tone]}</span>}
        </li>
      ))}
    </ul>
  );
}
