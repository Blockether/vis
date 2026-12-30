/** A model id as people say it: claude-opus-5-5 -> Claude Opus 5.5, gpt-6.3-astra -> GPT-6.3 Astra. */
export function modelName(id: string): string {
  const words: string[] = [];
  for (const part of id.split(/[-_]/).filter(Boolean)) {
    const last = words.at(-1);
    if (/^\d{1,2}$/.test(part) && last && /^\d+(\.\d+)*$/.test(last)) words[words.length - 1] = `${last}.${part}`;
    else if (/^\d/.test(part) && last === 'GPT') words[words.length - 1] = `GPT-${part}`;
    else words.push(ACRONYMS.has(part.toLowerCase()) ? part.toUpperCase() : part[0]!.toUpperCase() + part.slice(1));
  }
  return words.join(' ');
}

const ACRONYMS = new Set(['gpt', 'glm', 'ai', 'llm', 'oss', 'vl']);
