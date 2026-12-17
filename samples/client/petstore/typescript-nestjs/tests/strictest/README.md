# strictest regression test

Type-check the checked-in TypeScript NestJS client samples with the compiler options of `@tsconfig/strictest`. A consuming project compiles the generated client with its own compiler options, so the client must not contain code that is never read: `noUnusedLocals` and `noUnusedParameters` turn every unused import, local and parameter into an error. Only a parameter whose name starts with an underscore is exempt.

The options are written out in `tsconfig.json` instead of extending the preset, so the test stays pinned to one version of it. `exactOptionalPropertyTypes` is the one option of the preset that is still missing.

From this directory, run:

```sh
npm ci
npm test
```

TypeScript and the Nest packages are pinned, so the result doesn't depend on the versions in the generated `package.json`. `moduleResolution` is `bundler` because the generated relative imports have no file extension.
