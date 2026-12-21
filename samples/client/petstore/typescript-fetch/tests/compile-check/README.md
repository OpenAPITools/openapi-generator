# Compile check

A consuming project compiles the generated client with its own compiler options. This project type-checks the checked-in TypeScript Fetch samples with `strict` and the options the client has to compile under:

- `noUncheckedIndexedAccess`: regression coverage for #25643.
- `exactOptionalPropertyTypes`: the client must not assign or pass `undefined` to an optional property that isn't typed for it.

The samples are checked as a whole: apis, models and runtime. Builds that don't compile under `strict` yet are listed in `tsconfig.json` and only have their `runtime.ts` checked.

Declaration emit is checked separately in `../isolated-declarations`.

From this directory, run:

```sh
npm ci
npm test
```
