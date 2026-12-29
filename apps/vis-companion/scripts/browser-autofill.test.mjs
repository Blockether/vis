import { readFileSync } from 'node:fs';
import { JSDOM } from 'jsdom';
import { expect, it, vi } from 'vitest';

const body = readFileSync(new URL('../native/desktop/browser_autofill.js', import.meta.url), 'utf8');
const site = 'https://fixture.invalid';
const url = site + '/login';
const form = '<form method="post"><input type="email"><input type="password"></form>';

function page(html = form) {
  const { window } = new JSDOM(html, { url, runScripts: 'outside-only', pretendToBeVisual: true });
  Object.defineProperty(window, 'isSecureContext', { value: true });
  window.HTMLElement.prototype.checkVisibility = function () { return !this.hidden; };
  window.HTMLElement.prototype.getBoundingClientRect = () => new window.DOMRect(0, 0, 90, 24);
  const fill = window.eval('(function(site, address, login, secret) { ' + body + ' })');
  const submit = vi.fn();
  window.document.addEventListener('submit', submit);
  return {
    run: () => fill(site, url, 'test@example.invalid', 'synthetic-only'),
    values: () => [...window.document.querySelectorAll('input')].map(field => field.value),
    window, submit,
  };
}

it('fills only after confirmation, signals the site and never submits the form', () => {
  const { run, values, submit, window } = page();
  const input = vi.fn();
  window.document.addEventListener('input', input);
  expect(values()).toEqual(['', '']);
  expect(run()).toBe(true);
  expect(input).toHaveBeenCalledTimes(2);
  expect(values()).toEqual(['test@example.invalid', 'synthetic-only']);
  expect(submit).not.toHaveBeenCalled();
  expect(run()).toBe(false);
  window.close();
});

it('stops if the page changed while confirming', () => {
  const { run, values, window } = page();
  window.history.pushState(null, '', '/different');
  expect(run()).toBe(false);
  expect(values()).toEqual(['', '']);
  window.close();
});

it.each([
  ['different origin', form.replace('<form', '<form action="https://else.invalid"')],
  ['different port', form.replace('<form', '<form action="https://fixture.invalid:3000"')],
  ['signup', form.replace('type="password"', 'type="password" autocomplete="new-password"')],
  ['GET', form.replace('post', 'get')],
  ['hidden', form.replace('type="email"', 'type="email" hidden')],
  ['readonly', form.replace('type="password"', 'type="password" readonly')],
  ['another user', form.replace('type="email"', 'type="email" value="other@example.invalid"')],
  ['two forms', form + form],
  ['no form', '<input type="email"><input type="password">'],
])('leaves the form unchanged for %s', (_, html) => {
  const { run, values, window, submit } = page(html);
  const before = values();
  expect(run()).toBe(false);
  expect(values()).toEqual(before);
  expect(submit).not.toHaveBeenCalled();
  window.close();
});
