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

const logos = new Map([
  ['openai-codex', openai], ['openai', openai], ['codex', openai],
  ['github-copilot', copilot], ['copilot', copilot],
  ['anthropic-coding-plan', claude], ['anthropic', claude], ['claude', claude],
  ['zai', zai], ['zai-coding-plan', zai], ['openrouter', openrouter], ['opencode-go', opencode],
  ['ollama', ollama], ['lmstudio', lmstudio], ['mistral', mistral],
  ['alibaba-coding-plan', alibaba], ['alibaba-token-plan', alibaba], ['antigravity', antigravity],
]);

// A fixed light edge keeps black SVGs readable on dark surfaces without recoloring them.
const monochrome = new Set([copilot, zai, opencode, ollama, lmstudio]);
const keyline = {
  filter: 'drop-shadow(0.7px 0 0 white) drop-shadow(-0.7px 0 0 white) drop-shadow(0 0.7px 0 white) drop-shadow(0 -0.7px 0 white)',
};

/** The provider's logo, or its first letter. */
export function ProviderMark({ provider, className = 'size-4' }: { provider: Pick<RouterProvider, 'id' | 'label'>; className?: string }) {
  const logo = logos.get(provider.id);
  const size = `${className} shrink-0`;
  if (!logo) return <span aria-hidden="true" className={`${size} grid place-items-center`}>{provider.label.slice(0, 1)}</span>;
  if (logo === openai) {
    return <span aria-hidden="true" className={`${size} inline-block bg-current`}
      style={{ maskImage: `url("${logo}")`, maskSize: 'contain', maskRepeat: 'no-repeat', maskPosition: 'center' }} />;
  }
  return <img alt="" src={logo} className={size} style={monochrome.has(logo) ? keyline : undefined} />;
}
