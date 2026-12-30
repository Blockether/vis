import type { ClientCalls, ClientExtensions } from '../../lib/wire.generated.ts';

type SymbolDeclaration = ClientExtensions['extensions'][number]['symbols'][number];
export type PluginCall = ClientCalls['calls'][number];

/** The generated bindings use required positional or keyword string parameters. */
export function symbol(name: string, params: string[], tag: SymbolDeclaration['tag'], doc: string): SymbolDeclaration {
  return {
    name, tag, doc, hidden: false, params, varargs: false,
    contract: {
      version: 1, name, tag, description: doc, signature: '(' + params.join(', ') + ')',
      parameters: params.map(key => ({
        name: key, type: { kind: 'scalar', name: 'str' }, required: true,
        has_default: false, default_is_none: false, default_source: null, kind: 'positional_or_keyword',
      })),
      returns: { kind: 'any', name: 'Any' },
    },
  };
}

export function argumentsFor({ args, kwargs }: PluginCall, params: string[]) {
  if (args.length + Object.keys(kwargs).length !== params.length) throw new Error('Invalid plugin arguments.');
  return Object.fromEntries(params.map((key, index) => {
    const positional = index < args.length;
    if (positional === Object.hasOwn(kwargs, key)) throw new Error('Missing or repeated argument ' + key + '.');
    return [key, positional ? args[index] : kwargs[key]];
  }));
}
