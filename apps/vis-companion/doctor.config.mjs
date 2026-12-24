export default {
  // `npm run lint` starts Oxlint with `.oxlintrc.json`.
  adoptExistingLintConfig: false,
  supplyChain: { enabled: false },
  ignore: {
    files: [
      'dist*/**', 'android/**', 'ios/**',
      'coverage/**', 'build/**', 'target/**', 'graphify-out/**',
    ],
  },
};
