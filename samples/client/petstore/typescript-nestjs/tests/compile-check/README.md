# Compile check

The generated client is compiled by the consuming project, with that project's compiler options. This project type-checks the checked-in TypeScript NestJS client samples with `strict` and the options the client has to compile under:

- `verbatimModuleSyntax`: the client must not import interfaces and type aliases with a plain `import`.
- `allowUnusedLabels: false`: the client must not contain a label that is never used.
- `allowUnreachableCode: false`: the client must not contain code that can never run, such as statements after a `return`.
- `exactOptionalPropertyTypes`: the client must not assign or pass `undefined` to an optional property that isn't typed for it.
- `noFallthroughCasesInSwitch`: a non-empty `case` must end with `break`, `return` or `throw`.
- `noImplicitOverride`: the client must mark a member that overrides one of its base class with `override`.
- `noImplicitReturns`: a function must return a value on every code path or on none.
- `noPropertyAccessFromIndexSignature`: the client must read a key of an index signature with `obj['key']`, not `obj.key`.
- `noUncheckedIndexedAccess`: the client must handle `undefined` when it reads from an array or an index signature.
- `isolatedModules`: the client must not re-export a type without `export type`.

The classes Nest injects (`HttpService`, `HttpClient`, `Configuration`) are imported as values on purpose, `emitDecoratorMetadata` needs them at runtime.

From this directory, run:

```sh
npm ci
npm test
```

TypeScript and the Nest packages are pinned, so the result doesn't depend on the versions in the generated `package.json`. `moduleResolution` is `bundler` in `tsconfig.json` because the relative imports of these samples have no file extension.

`npm test` runs a second check with `tsconfig.nodenext.json`. It compiles the samples in `builds/esm`, which are generated with `importFileExtension=.js`, as ES modules with `module: nodenext`. TypeScript treats them as ES modules because `builds/esm/package.json` sets `"type": "module"`. That file is written by hand. The `paths` of this check point to declaration files, because an ES module can't import a directory.
