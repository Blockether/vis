/**
 * The React Compiler of the app build and of the unit tests with a DOM, so they run the code that ships.
 * Vite compiles nothing for a test in node: it renders once, and a cache changes nothing there.
 *
 * It is this app's React checker and its optimizer. Every build runs the full Rules-of-React analysis
 * (purity, immutability, hook rules, manual memoization). `all_errors` stops the build on a broken rule
 * and on a manual memo that the compiler cannot keep.
 */
export const REACT_COMPILER = { target: '19', panicThreshold: 'all_errors' } as const;
