# Compile check

A consuming project compiles the generated client with its own compiler options. This project type-checks the checked-in TypeScript Fetch samples with `strict` and the options the client has to compile under:

- `allowUnusedLabels: false`: the client must not contain a label that is never used.
- `allowUnreachableCode: false`: the client must not contain code that can never run, such as statements after a `return`.
- `exactOptionalPropertyTypes`: the client must not assign or pass `undefined` to an optional property that isn't typed for it.
- `noFallthroughCasesInSwitch`: a non-empty `case` must end with `break`, `return` or `throw`.
- `noImplicitOverride`: the client must mark a member that overrides one of its base class with `override`.
- `noImplicitReturns`: a function must return a value on every code path or on none.
- `noPropertyAccessFromIndexSignature`: the client must read a key of an index signature with `obj['key']`, not `obj.key`.
- `noUncheckedIndexedAccess`: regression coverage for #25643.
- `isolatedModules`: the client must not re-export a type without `export type`.

The samples are checked as a whole: apis, models and runtime. Builds that don't compile under `strict` yet are listed in `tsconfig.json` and only have their `runtime.ts` checked.

Declaration emit is checked separately in `../isolated-declarations`.

From this directory, run:

```sh
npm ci
npm test
```
