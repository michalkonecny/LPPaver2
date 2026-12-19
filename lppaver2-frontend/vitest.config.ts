import { fileURLToPath } from 'node:url';
import { mergeConfig, defineConfig, configDefaults } from 'vitest/config';
import viteConfig from './vite.config';

// Node 25 turns on its own localStorage, which has no methods without --localstorage-file and hides jsdom's;
// Pinia's devtools read it on import. Turn it off where Node has it (from 22.4).
const execArgv = process.allowedNodeEnvironmentFlags.has('--experimental-webstorage')
  ? ['--no-experimental-webstorage']
  : [];

export default mergeConfig(
  viteConfig,
  defineConfig({
    test: {
      environment: 'jsdom',
      exclude: [...configDefaults.exclude, 'e2e/**'],
      root: fileURLToPath(new URL('./', import.meta.url)),
      poolOptions: { forks: { execArgv }, threads: { execArgv } },
    },
  }),
);
