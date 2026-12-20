# Compile check

A consuming project compiles the runtime with its own compiler options. This project type-checks all checked-in TypeScript Fetch runtime samples with `strict` and the options the runtime has to compile under:

- `noUncheckedIndexedAccess`: regression coverage for #25643.
- `exactOptionalPropertyTypes`: the runtime must not assign or pass `undefined` to an optional property that isn't typed for it.

Declaration emit is checked separately in `../isolated-declarations`.

From this directory, run:

```sh
npm ci
npm test
```
