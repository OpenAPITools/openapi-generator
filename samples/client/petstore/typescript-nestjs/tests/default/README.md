# Runtime tests

This project runs the generated TypeScript NestJS clients and checks the requests they send. It has one test file per `httpClient` mode:

- `test/axios.test.ts` for `builds/runtime-tests-axios` (`httpClient=axios`, the default)
- `test/http-client.test.ts` for `builds/runtime-tests-http-client` (`httpClient=http-client`)

Each test starts a Nest application that imports the generated `ApiModule` and calls an operation of the generated service. The request stops at the last step before the network: the axios adapter in one mode, `fetch` in the other. No server runs and no port is opened.

From this directory, run:

```sh
npm ci
npm test
```

`npm test` compiles the tests and the two clients with `tsc` and runs the result with `node --test`. The project compiles to CommonJS because the generated relative imports have no file extension. Node.js 20.19 or later is required, the Nest packages are ES modules and are loaded with `require()`.

## Adding a case

The clients are generated from `modules/openapi-generator/src/test/resources/3_0/typescript-nestjs/runtime-tests.yaml`. Add the operation there, regenerate the two clients and add a test to each test file:

```sh
./bin/generate-samples.sh bin/configs/typescript-nestjs-runtime-tests-*.yaml
```
