/**
 * The white label of the web app, as one checked record.
 *
 * A brand comes from the build (`VIS_WEB_BRAND`) or from the gateway that serves
 * the page (`GET /v1/web/brand`). Its rules are those of `web_brand` in the
 * gateway contract. This module uses no DOM: the Vite config checks a build
 * brand with it.
 */
import {
  BRAND_HREF as HREF, BRAND_LINK_PROPERTIES as LINK, BRAND_PROPERTIES as BRAND, BRAND_THEME_PROPERTIES as THEME,
} from './gateway-vocabulary.generated.ts';
import viewSchema from '../../../../contract/schema/view.json' with { type: 'json' };
import { BRAND_THEMES } from './themes.generated.ts';
import { jsonObject, record } from './unchecked.ts';
import type { WebBrand } from './wire.generated.ts';

const ICONS: readonly string[] = viewSchema.$defs.app_icon.enum;

type BrandLink = NonNullable<WebBrand['links']>[number];

interface TextRule {
  minLength?: number;
  maxLength?: number;
  pattern?: string;
}

function textFault(name: string, value: unknown, rule: TextRule): string | null {
  if (typeof value !== 'string') return `${name} must be a string`;
  if (value.length < (rule.minLength ?? 0)) return `${name} is empty`;
  const max = rule.maxLength;
  // The contract counts characters. Count them only when the UTF-16 length is over the limit.
  if (max !== undefined && value.length > max && [...value].length > max) {
    return `${name} is longer than ${max} characters`;
  }
  if (rule.pattern !== undefined && !new RegExp(rule.pattern).test(value)) {
    return `${name} does not match ${rule.pattern}`;
  }
  return null;
}

function keyFault(name: string, value: object, known: object): string | null {
  const extra = Object.keys(value).find((key) => !(key in known));
  return extra === undefined ? null : `${name} has the unknown key ${extra}`;
}

function linksFault(links: unknown): string | null {
  if (!Array.isArray(links)) return 'links must be a list';
  if (links.length > BRAND.links.maxItems) return `links has more than ${BRAND.links.maxItems} items`;
  for (const [index, item] of links.entries()) {
    const at = `links[${index}]`;
    const link = record<BrandLink>(item);
    if (!link) return `${at} must be an object`;
    const fault =
      keyFault(at, link, LINK) ??
      (ICONS.includes(link.icon as string) ? null : `${at}.icon is not an app icon`) ??
      textFault(`${at}.label`, link.label, LINK.label) ??
      textFault(`${at}.href`, link.href, HREF);
    if (fault) return fault;
  }
  return null;
}

function themeFault(value: unknown): string | null {
  const theme = record<NonNullable<WebBrand['theme']>>(value);
  if (!theme) return 'theme must be an object';
  const { label, base } = theme;
  const fault =
    keyFault('theme', theme, THEME) ??
    textFault('theme.base', base, THEME.base) ??
    (BRAND_THEMES.some((choice) => choice.id === base) ? null : `theme.base is not a shipped theme: ${String(base)}`) ??
    (label === undefined ? null : textFault('theme.label', label, THEME.label));
  if (fault || theme.colors === undefined) return fault;
  const colors = jsonObject(theme.colors);
  if (!colors) return 'theme.colors must be an object';
  if (Object.keys(colors).length > THEME.colors.maxProperties) {
    return `theme.colors has more than ${THEME.colors.maxProperties} keys`;
  }
  for (const [key, color] of Object.entries(colors)) {
    const colorFault =
      textFault(`theme.colors key ${key}`, key, THEME.colors.propertyNames) ??
      textFault(`theme.colors.${key}`, color, THEME.colors.additionalProperties);
    if (colorFault) return colorFault;
  }
  return null;
}

/** Why `value` is not a brand, or null when it is one. */
export function brandFault(value: unknown): string | null {
  const brand = record<WebBrand>(value);
  if (!brand) return 'the brand must be an object';
  const { name, logo, href, links, theme } = brand;
  return (
    keyFault('the brand', brand, BRAND) ??
    (name === undefined ? null : textFault('name', name, BRAND.name)) ??
    (logo === undefined ? null : textFault('logo', logo, BRAND.logo)) ??
    (href === undefined ? null : textFault('href', href, HREF)) ??
    (links === undefined ? null : linksFault(links)) ??
    (theme === undefined ? null : themeFault(theme))
  );
}

/** `value` as a brand. A value that breaks a rule gives no brand at all, never a part of one. */
export function brandOf(value: unknown): WebBrand {
  return brandFault(value) === null ? (value as WebBrand) : {};
}
