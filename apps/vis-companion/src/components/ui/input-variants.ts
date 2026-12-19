import { cva } from 'class-variance-authority';
import { fieldClass } from './classes';

const field = [fieldClass, 'h-(--layout-field) py-(--layout-hairline)'];

// Size names change from compact to default and from form to lg.
export const inputVariants = cva('', {
  variants: {
    size: {
      default: field,
      lg: [field, 'type-form-input'],
      none: '',
    },
    hasIcon: { true: '', false: '' },
    hasAction: { true: '', false: '' },
  },
  compoundVariants: [
    { size: ['default', 'lg'], hasIcon: true, class: 'pl-(--layout-action) sm:pl-(--layout-row)' },
    { size: ['default', 'lg'], hasAction: true, class: 'pr-(--layout-button) mouse:pr-(--layout-action) [&::-webkit-search-cancel-button]:hidden' },
  ],
  defaultVariants: { size: 'default' },
});
