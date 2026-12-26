import { expect, it } from 'vitest';
import { textLanguage } from './text-language';

it.each([
  ['pl', 'Zmiana jest na main, a testy przechodzą.'],
  ['pl', 'Popraw to teraz, bo nie dziala na telefonie'],
  ['en', 'The change is on main and the tests pass.'],
  ['de', 'Die Änderung ist auf main und die Tests laufen noch.'],
  ['fr', 'Le changement est dans la branche et les tests sont verts.'],
  ['es', 'El cambio está en la rama y las pruebas pasan.'],
  ['uk', 'Зміни вже є в основній гілці.'],
  ['ru', 'Изменения уже в основной ветке, тесты были зелёные.'],
])('names %s from everyday words', (language, text) => {
  expect(textLanguage(text)).toBe(language);
});

it('does not guess from code, a path or one word', () => {
  for (const text of ['', 'ok', '12:30', '```\nthe and is are to of\n```', '/the/and/is/are']) {
    expect(textLanguage(text), text).toBeUndefined();
  }
});

it('reads the prose around code, not the code', () => {
  expect(textLanguage('To jest `the and is are to of in that` i nie działa.')).toBe('pl');
});
