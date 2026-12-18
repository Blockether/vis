import alibaba from '@lobehub/icons-static-svg/icons/alibabacloud-color.svg';
import antigravity from '@lobehub/icons-static-svg/icons/antigravity-color.svg';
import claude from '@lobehub/icons-static-svg/icons/claude-color.svg';
import copilot from '@lobehub/icons-static-svg/icons/githubcopilot.svg';
import lmstudio from '@lobehub/icons-static-svg/icons/lmstudio.svg';
import mistral from '@lobehub/icons-static-svg/icons/mistral-color.svg';
import ollama from '@lobehub/icons-static-svg/icons/ollama.svg';
import openai from '@lobehub/icons-static-svg/icons/openai.svg';
import opencode from '@lobehub/icons-static-svg/icons/opencode.svg';
import openrouter from '@lobehub/icons-static-svg/icons/openrouter-color.svg';
import zai from '@lobehub/icons-static-svg/icons/zai.svg';
import type { RouterProvider } from '../lib/types';

type Mark = { src: string; tint?: string };

// Keep single-color marks legible on both surfaces. OpenRouter's lime needs a darker shade on light paper.
const openaiMark = { src: openai, tint: 'light-dark(#087f69, #42d4af)' };
const copilotMark = { src: copilot, tint: 'light-dark(#7542c9, #bf98ff)' };
const zaiMark = { src: zai, tint: 'light-dark(#3454cf, #8caaff)' };
const claudeMark = { src: claude };
const alibabaMark = { src: alibaba };

const logos = new Map<string, Mark>([
  ['openai-codex', openaiMark], ['openai', openaiMark], ['codex', openaiMark],
  ['github-copilot', copilotMark], ['copilot', copilotMark],
  ['anthropic-coding-plan', claudeMark], ['anthropic', claudeMark], ['claude', claudeMark],
  ['zai', zaiMark], ['zai-coding-plan', zaiMark],
  ['openrouter', { src: openrouter, tint: 'light-dark(#5b7800, #c8ff00)' }],
  ['opencode-go', { src: opencode, tint: 'light-dark(#a33f73, #f295bf)' }],
  ['ollama', { src: ollama, tint: 'light-dark(#256287, #83c7f1)' }],
  ['lmstudio', { src: lmstudio, tint: 'light-dark(#6544c3, #ae9aff)' }],
  ['mistral', { src: mistral }],
  ['alibaba-coding-plan', alibabaMark], ['alibaba-token-plan', alibabaMark],
  ['antigravity', { src: antigravity }],
]);

/** The provider's logo, or its first letter. */
export function ProviderMark({ provider, className = 'size-4' }: { provider: Pick<RouterProvider, 'id' | 'label'>; className?: string }) {
  const logo = logos.get(provider.id);
  const size = `${className} shrink-0`;
  if (!logo) return <span aria-hidden="true" className={`${size} grid place-items-center`}>{provider.label.slice(0, 1)}</span>;
  if (!logo.tint) return <img alt="" src={logo.src} className={size} />;
  return (
    <span aria-hidden="true" className={size}
      style={{ backgroundColor: logo.tint, mask: `url("${logo.src}") center / contain no-repeat` }} />
  );
}
