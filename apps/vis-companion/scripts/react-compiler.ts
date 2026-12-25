/**
 * The React Compiler of the app build and of its unit tests, so the tests run the code that ships.
 *
 * It is this app's React checker and its optimizer. Every build runs the full Rules-of-React analysis
 * (purity, immutability, hook rules, manual memoization). `all_errors` stops the build on a broken rule
 * and on a manual memo that the compiler cannot keep.
 */
export const REACT_COMPILER = { target: '19', panicThreshold: 'all_errors' } as const;
