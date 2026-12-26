import { createContext } from 'react';

/** The language of the message around a paragraph. A new one makes the paragraph read its lines again. */
export const ProseLanguage = createContext<string | undefined>(undefined);

/**
 * The language of a text, so the browser splits its words by the right rules (`lang`).
 *
 * It counts the short words that each language uses all the time, and the letters that few
 * languages share. The table is small and answers in a fraction of a millisecond. A language
 * library of the same accuracy adds 250 KB to the app.
 */
const LANGUAGES: Record<string, [words: string, letters: string]> = {
  en: ['the and is are to of in that it for with this was not you on be have as but from please can fix when what all now', ''],
  pl: ['i w na z się nie to jest że do są od po jak ale czy tylko już dla przez może mi co tak teraz gdy oraz bo więc jeszcze sie zeby prosze popraw zrob', 'ąęłśżźćń'],
  de: ['der die das und ist nicht ein eine zu den mit auf für von sich im auch es wird noch bitte dem sind wenn aber ich', 'ßäöü'],
  fr: ['le la les et est des une un dans pour que qui pas sur avec sont ce au du ne plus vous cette mais il je', 'çœèêàùûî'],
  es: ['el la los las y es en que de un una por con para no se del al está son como pero más lo ya sin', 'ñ¿¡áíóú'],
  it: ['il la di che è e un una per non sono con del della nel gli le i si anche ma più come ancora questo', 'èòàùì'],
  pt: ['o a os as e é em que de um uma não por com para do da no na se está são mais ao mas já também', 'ãõçêâ'],
  nl: ['de het een en is van op niet dat zijn met voor aan te in er ook maar wordt nog naar deze als ik je', ''],
  sv: ['och är att det som en på för med inte av till har den ett om men nu kan jag så eller från', 'åäö'],
  da: ['og er at det som en på for med ikke af til har den et om men nu kan jeg så eller fra', 'æøå'],
  cs: ['a je na se v že to s z do ne ale jako pro by jsou jen už byl po tak co když nebo při ještě', 'ěřůťďýžšč'],
  hu: ['a az és nem hogy is egy van ez meg de csak már ha volt vagy mint még kell most', 'őűöüó'],
  tr: ['ve bir bu için ile de da değil olarak var çok daha ama gibi ne kadar sonra şimdi', 'ğışç'],
};
/** A text of another script holds none of the words above. Its letters name the language. */
const SCRIPTS: [RegExp, string][] = [
  [/[іїєґ]/u, 'uk'],
  [/[ыэё]/u, 'ru'],
  [/[α-ω]/u, 'el'],
  [/\p{Script=Cyrillic}/u, 'ru'],
];
/** The start of a long text already tells its language. */
const SAMPLE = 2000;
/** A word gives one point and a rare letter gives this much. */
const LETTER = 0.5;
/** Fewer points can come from chance, such as one English word in another language. */
const ENOUGH = 2;

const wordIndex = new Map<string, string[]>();
const letterIndex = new Map<string, string[]>();
for (const [language, [words, letters]] of Object.entries(LANGUAGES)) {
  for (const word of words.split(' ')) wordIndex.set(word, [...(wordIndex.get(word) ?? []), language]);
  for (const letter of letters) letterIndex.set(letter, [...(letterIndex.get(letter) ?? []), language]);
}

/** The language code of `text`, or undefined when the text does not tell it. */
export function textLanguage(text: string): string | undefined {
  // Code, addresses and paths are not words of a language.
  const sample = text.slice(0, SAMPLE).toLowerCase()
    .replace(/```[\s\S]*?(?:```|$)|`[^`\n]*`|https?:\/\/\S+|\S*[/_\\]\S*/g, ' ');
  const letters = sample.match(/\p{L}/gu)?.length ?? 0;
  if (!letters) return undefined;
  if ((sample.match(/[\p{Script=Cyrillic}\p{Script=Greek}]/gu)?.length ?? 0) > letters / 2)
    return SCRIPTS.find(([mark]) => mark.test(sample))?.[1];

  const points = new Map<string, number>();
  const give = (languages: string[] | undefined, count: number) => {
    // A mark that languages share says less about each of them.
    for (const language of languages ?? []) points.set(language, (points.get(language) ?? 0) + count / Math.sqrt(languages!.length));
  };
  for (const [word] of sample.matchAll(/\p{L}+/gu)) give(wordIndex.get(word), 1);
  for (const letter of sample) if (letter > '\u007f') give(letterIndex.get(letter), LETTER);

  const [best, next] = [...points].sort(([, a], [, b]) => b - a);
  return best && best[1] >= ENOUGH && best[1] > (next?.[1] ?? 0) * 1.15 ? best[0] : undefined;
}
