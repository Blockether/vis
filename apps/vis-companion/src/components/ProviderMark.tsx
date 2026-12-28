import perplexity from '@lobehub/icons-static-svg/icons/perplexity-color.svg';
import siliconcloud from '@lobehub/icons-static-svg/icons/siliconcloud-color.svg';
import deepinfra from '@lobehub/icons-static-svg/icons/deepinfra-color.svg';
import cohere from '@lobehub/icons-static-svg/icons/cohere-color.svg';
import cloudflare from '@lobehub/icons-static-svg/icons/cloudflare-color.svg';
import nvidia from '@lobehub/icons-static-svg/icons/nvidia-color.svg';
import huggingface from '@lobehub/icons-static-svg/icons/huggingface-color.svg';
import vercel from '@lobehub/icons-static-svg/icons/vercel.svg';
import sambanova from '@lobehub/icons-static-svg/icons/sambanova-color.svg';
import together from '@lobehub/icons-static-svg/icons/together-color.svg';
import fireworks from '@lobehub/icons-static-svg/icons/fireworks-color.svg';
import cerebras from '@lobehub/icons-static-svg/icons/cerebras-color.svg';
import groq from '@lobehub/icons-static-svg/icons/groq.svg';
import xiaomimimo from '@lobehub/icons-static-svg/icons/xiaomimimo.svg';
import xai from '@lobehub/icons-static-svg/icons/xai.svg';
import kimi from '@lobehub/icons-static-svg/icons/kimi.svg';
import moonshot from '@lobehub/icons-static-svg/icons/moonshot.svg';
import minimax from '@lobehub/icons-static-svg/icons/minimax-color.svg';
import deepseek from '@lobehub/icons-static-svg/icons/deepseek-color.svg';
import alibaba from '@lobehub/icons-static-svg/icons/alibabacloud-color.svg';
import antigravity from '@lobehub/icons-static-svg/icons/antigravity-color.svg';
import claude from '@lobehub/icons-static-svg/icons/claude-color.svg';
import copilot from '@lobehub/icons-static-svg/icons/githubcopilot.svg';
import lmstudio from '@lobehub/icons-static-svg/icons/lmstudio.svg';
import mistral from '@lobehub/icons-static-svg/icons/mistral-color.svg';
import ollama from '@lobehub/icons-static-svg/icons/ollama.svg';
import openai from '@lobehub/icons-static-svg/icons/openai.svg';
import opencode from '@lobehub/icons-static-svg/icons/opencode.svg';
import openrouter from '@lobehub/icons-static-svg/icons/openrouter.svg';
import zai from '@lobehub/icons-static-svg/icons/zai.svg';
import type { RouterProvider } from '../lib/wire.generated';

const logos = new Map([
  ['deepseek', deepseek],
  ['minimax', minimax],
  ['moonshotai', moonshot],
  ['kimi-code-plan-global', kimi],
  ['xai', xai],
  ['opencode', opencode],
  ['minimax-coding-plan', minimax],
  ['xiaomi', xiaomimimo],
  ['alibaba', alibaba],
  ['groq', groq],
  ['cerebras', cerebras],
  ['fireworks-ai', fireworks],
  ['togetherai', together],
  ['sambanova', sambanova],
  ['vercel', vercel],
  ['huggingface', huggingface],
  ['nvidia', nvidia],
  ['cloudflare-ai-gateway', cloudflare],
  ['cohere', cohere],
  ['deepinfra', deepinfra],
  ['siliconflow', siliconcloud],
  ['perplexity-agent', perplexity],
  ['openai-codex', openai], ['openai', openai], ['codex', openai],
  ['github-copilot', copilot], ['copilot', copilot],
  ['anthropic-coding-plan', claude], ['anthropic', claude], ['claude', claude],
  ['zai', zai], ['zai-coding-plan', zai], ['openrouter', openrouter], ['opencode-go', opencode],
  ['ollama', ollama], ['lmstudio', lmstudio], ['mistral', mistral],
  ['alibaba-coding-plan', alibaba], ['alibaba-token-plan', alibaba], ['antigravity', antigravity],
]);

// OpenRouter's own colour is a lime that nobody can see on paper.
const monochrome = new Set([openai, openrouter, copilot, zai, ollama, lmstudio, opencode, moonshot, kimi, xai, xiaomimimo, groq, vercel]);

/** The provider's logo, or its first letter. */
export function ProviderMark({ provider, className = 'size-(--vis-icon-row)' }: { provider: Pick<RouterProvider, 'id' | 'label'>; className?: string }) {
  const logo = logos.get(provider.id);
  const size = `${className} shrink-0`;
  if (!logo) return <span aria-hidden="true" className={`${size} grid place-items-center`}>{provider.label.slice(0, 1)}</span>;
  if (monochrome.has(logo)) {
    return <span aria-hidden="true" className={`${size} inline-block bg-current`}
      style={{ maskImage: `url("${logo}")`, maskSize: 'contain', maskRepeat: 'no-repeat', maskPosition: 'center' }} />;
  }
  return <img alt="" src={logo} className={size} />;
}
