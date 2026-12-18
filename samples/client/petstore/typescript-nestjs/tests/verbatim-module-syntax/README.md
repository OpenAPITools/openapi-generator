# verbatimModuleSyntax regression test

Type-check the checked-in TypeScript NestJS client samples with `verbatimModuleSyntax` enabled. A consuming project compiles the generated client with its own compiler options, so the client must not import interfaces and type aliases with a plain `import`.

The classes Nest injects (`HttpService`, `Configuration`) are imported as values on purpose, `emitDecoratorMetadata` needs them at runtime.

From this directory, run:

```sh
npm ci
npm test
```

TypeScript and the Nest packages are pinned, so the result doesn't depend on the versions in the generated `package.json`. `moduleResolution` is `bundler` because the generated relative imports have no file extension. `strict` is off to keep this test focused on module syntax.
