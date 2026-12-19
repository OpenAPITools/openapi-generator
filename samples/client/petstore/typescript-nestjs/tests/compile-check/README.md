# Compile check

The generated client is compiled by the consuming project, with that project's compiler options. This project type-checks the checked-in TypeScript NestJS client samples with the options the client has to compile under:

- `verbatimModuleSyntax`: the client must not import interfaces and type aliases with a plain `import`.
- `exactOptionalPropertyTypes`: the client must not assign or pass `undefined` to an optional property that isn't typed for it.

The classes Nest injects (`HttpService`, `Configuration`) are imported as values on purpose, `emitDecoratorMetadata` needs them at runtime.

From this directory, run:

```sh
npm ci
npm test
```

TypeScript and the Nest packages are pinned, so the result doesn't depend on the versions in the generated `package.json`. `moduleResolution` is `bundler` because the generated relative imports have no file extension. `strictNullChecks` is on because `exactOptionalPropertyTypes` requires it, the rest of `strict` stays off.
