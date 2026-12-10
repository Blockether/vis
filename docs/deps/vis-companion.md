# vis-companion dependencies

The rows are the npm packages that the shadcn/ui component registry
(`apps/vis-companion/src/components/ui/`) adds. Sizes are minified and gzipped.

| Name | Reason | Size cost |
| --- | --- | --- |
| `clsx` | `cn()` joins conditional class names. | About 0.3 KB. |
| `tailwind-merge` | `cn()` removes a class when a later class sets the same property, so a caller can change a component class. | About 8 KB. |
| `class-variance-authority` | `cva()` gives each component its `variant` and `size` classes. | About 0.5 KB. |
| `@radix-ui/react-slot` | `asChild`: a component gives its props and classes to its child element. | About 1 KB. |
| `@radix-ui/react-switch` | `Switch`: the switch role, keyboard and form value. | About 2 KB, with Radix parts that the other Radix packages share. |
| `@radix-ui/react-checkbox` | `Checkbox`: the checkbox role, the mixed state, keyboard and form value. | About 2 KB, with shared Radix parts. |

## Routing spike

| Name | Reason | Size cost |
| --- | --- | --- |
| `@tanstack/react-router` | Match Companion's existing hash routes without remounting its shell. | Measured with Start. |
| `@tanstack/history` | Keep document query keys separate from the route fragment. | Already in Router's dependency tree. |
| `@tanstack/react-start` | Prerender a static SPA shell for the gateway and Capacitor. | Together with Router: +135,357 B minified, +46,266 B gzipped across all web JavaScript chunks. |
