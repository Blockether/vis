# vis-companion dependencies

The rows are the npm packages that the shadcn/ui component registry
(`apps/vis-companion/src/components/ui/`) adds. Sizes are minified and gzipped.

| Name | Reason | Size cost |
| --- | --- | --- |
| `clsx` | `cn()` joins conditional class names. | About 0.3 KB. |
| `tailwind-merge` | `cn()` removes a class when a later class sets the same property, so a caller can change a component class. | About 8 KB. |
| `class-variance-authority` | `cva()` gives each component its `variant` and `size` classes. | About 0.5 KB. |
| `@radix-ui/react-slot` | `asChild`: a component gives its props and classes to its child element. | About 1 KB. |
