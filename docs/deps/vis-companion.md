# vis-companion dependencies

Sizes are minified and gzipped. UI dependencies are used by the shadcn/ui registry
(`apps/vis-companion/src/components/ui/`).

| Name | Reason | Size cost |
| --- | --- | --- |
| `clsx` | `cn()` joins conditional class names. | About 0.3 KB. |
| `tailwind-merge` | `cn()` removes a class when a later class sets the same property, so a caller can change a component class. | About 8 KB. |
| `class-variance-authority` | `cva()` gives each component its `variant` and `size` classes. | About 0.5 KB. |
| `@radix-ui/react-slot` | `asChild`: a component gives its props and classes to its child element. | About 1 KB. |
| `@radix-ui/react-switch` | `Switch`: the switch role, keyboard and form value. | About 2 KB, with Radix parts that the other Radix packages share. |
| `@radix-ui/react-checkbox` | `Checkbox`: the checkbox role, the mixed state, keyboard and form value. | About 2 KB, with shared Radix parts. |
| `effect` | Scopes gateway requests and attach streams, and schedules reconnects. | +16.9 kB gzip (+47.5 kB raw) across the web JavaScript build. |
