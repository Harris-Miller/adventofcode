import { defineConfig } from 'oxlint';
import { ecmaRules, jsTsFilesAll, tsFiles, typescriptRules } from 'oxlint-config-harris';

export default defineConfig({
  categories: { correctness: 'off' },
  options: { denyWarnings: true, typeAware: true, reportUnusedDisableDirectives: 'error' },
  overrides: [
    {
      files: jsTsFilesAll,
      env: { bun: true },
      plugins: ['eslint', 'import', 'oxc', 'promise'],
      rules: {
        ...ecmaRules,
        'no-console': 'off',
        'eslint/func-names': 'off',
      },
    },
    {
      files: tsFiles,
      plugins: ['typescript'],
      rules: {
        ...typescriptRules,
        'typescript/consistent-return': 'off',
        // Without `noUncheckedIndexedAccess` it flags every `=== undefined` check on a Record / array / regex index.
        'typescript/no-unnecessary-condition': 'off',
        // this will be changes to this upstream, remove once done
        'typescript/switch-exhaustiveness-check': [
          'error',
          { considerDefaultExhaustiveForUnions: true, requireDefaultForNonUnion: true },
        ],
        'typescript/explicit-module-boundary-types': 'off',
      },
    },
  ],
});
