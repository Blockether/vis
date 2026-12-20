import { cva } from 'class-variance-authority';
import { fieldClass } from './classes';

const field = [fieldClass, 'h-(--layout-field) py-(--layout-field-block)'];

export const inputVariants = cva('', {
  variants: {
    size: {
      default: field,
      none: '',
    },
    hasIcon: { true: '', false: '' },
    hasAction: { true: '', false: '' },
  },
  compoundVariants: [
    { size: 'default', hasIcon: true, class: 'pl-(--layout-nested)' },
    { size: 'default', hasAction: true, class: 'pr-(--layout-button) mouse:pr-(--layout-action) [&::-webkit-search-cancel-button]:hidden' },
  ],
  defaultVariants: { size: 'default' },
});
