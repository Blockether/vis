import alibaba from '@lobehub/icons-static-svg/icons/alibabacloud-color.svg';
import antigravity from '@lobehub/icons-static-svg/icons/antigravity-color.svg';
import claude from '@lobehub/icons-static-svg/icons/claude-color.svg';
import copilot from '@lobehub/icons-static-svg/icons/githubcopilot.svg';
import openai from '@lobehub/icons-static-svg/icons/openai.svg';
import opencode from '@lobehub/icons-static-svg/icons/opencode.svg';
import openrouter from '@lobehub/icons-static-svg/icons/openrouter.svg';
import zai from '@lobehub/icons-static-svg/icons/zai.svg';
import type { RouterProvider } from '../lib/types';

const logos = new Map([
  ['openai-codex', openai], ['openai', openai], ['codex', openai],
  ['github-copilot', copilot], ['copilot', copilot],
  ['anthropic-coding-plan', claude], ['anthropic', claude], ['claude', claude],
  ['zai-coding-plan', zai], ['openrouter', openrouter], ['opencode-go', opencode],
  ['alibaba-token-plan', alibaba], ['antigravity', antigravity],
]);

/** The provider's logo, or its first letter. */
export function ProviderMark({ provider, className = 'size-4' }: { provider: RouterProvider; className?: string }) {
  const logo = logos.get(provider.id);
  if (!logo) return <span aria-hidden="true">{provider.label.slice(0, 1)}</span>;
  const size = `${className} shrink-0`;
  if (logo === claude || logo === alibaba || logo === antigravity) {
    return <img alt="" src={logo} className={size} />;
  }
  // Monochrome marks follow the text in light and dark themes.
  return <span aria-hidden="true" className={`${size} bg-current`} style={{ mask: `url("${logo}") center / contain no-repeat` }} />;
}
