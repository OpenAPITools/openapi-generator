## @openapitools/typescript-nestjs-petstore@1.0.0

### Building

To install the required dependencies and to build the typescript sources run:
```
npm install
npm run build
```

#### General usage

In your Nestjs project:


```
// without configuring providers
import { ApiModule } from '@openapitools/typescript-nestjs-petstore';

@Module({
    imports: [
        ApiModule
    ],
    providers: []
})
export class AppModule {}
```

```
// configuring providers
import { ApiModule, Configuration } from '@openapitools/typescript-nestjs-petstore';
import type { ConfigurationParameters } from '@openapitools/typescript-nestjs-petstore';

export function apiConfigFactory (): Configuration => {
  const params: ConfigurationParameters = {
    // set configuration parameters here.
  }
  return new Configuration(params);
}

@Module({
    imports: [ ApiModule.forRoot(apiConfigFactory) ],
    declarations: [ AppComponent ],
    providers: [],
    bootstrap: [ AppComponent ]
})
export class AppModule {}
```

```
import { DefaultApi } from '@openapitools/typescript-nestjs-petstore';

export class AppComponent {
    constructor(private apiGateway: DefaultApi) { }
}
```

Note: The ApiModule a dynamic module and instantiated once app wide.
This is to ensure that all services are treated as singletons.

#### Using multiple swagger files / APIs / ApiModules
In order to use multiple `ApiModules` generated from different swagger files,
you can create an alias name when importing the modules
in order to avoid naming conflicts:
```
import { ApiModule } from 'my-api-path';
import { ApiModule as OtherApiModule } from 'my-other-api-path';

@Module({
  imports: [
    ApiModule,
    OtherApiModule
  ]
})
export class AppModule {

}
```


### Set service base path
If different than the generated base path, during app bootstrap, you can provide the base path to your service.

```
import { BASE_PATH } from '@openapitools/typescript-nestjs-petstore';

bootstrap(AppComponent, [
    { provide: BASE_PATH, useValue: 'https://your-web-service.com' },
]);
```
or

```
import { BASE_PATH } from '@openapitools/typescript-nestjs-petstore';

@Module({
    imports: [],
    declarations: [ AppComponent ],
    providers: [ provide: BASE_PATH, useValue: 'https://your-web-service.com' ],
    bootstrap: [ AppComponent ]
})
export class AppModule {}
```

### Configuring the module with `forRootAsync`

You can also use the Nestjs Config Module/Service to configure your app with `forRootAsync`.

```
@Module({
    imports: [
      ApiModule.forRootAsync({
        imports: [ConfigModule],
        inject: [ConfigService],
        useFactory: (config: ConfigService): Configuration => {
          const params: ConfigurationParameters = {
            // set configuration parameters here.
            basePath: config.get('API_URL'),
          };
          return new Configuration(params);
        },
      })
    ],
    declarations: [ AppComponent ],
    providers: [],
    bootstrap: [ AppComponent ]
})
export class AppModule {}
```

#### HTTP client

The services send their requests with the `HttpClient` of [@nestjs/http-client](https://github.com/nestjs/http-client), which is built on `fetch` and needs NestJS 11 or later. Every method returns a `Promise` of an `HttpResponse`, the response body is in `data`:

```
const { data } = await defaultService.getSomething();
```

What to know when you come from the Axios based client:

* A response outside 2xx rejects with `HttpResponseError` (`status`, `headers`, `body`), a timeout with `HttpTimeoutError`, a connection error with `HttpNetworkError`.
* `GET`, `HEAD`, `OPTIONS`, `PUT` and `DELETE` requests are sent up to 3 times by default: again after a connection error, a timeout or a 408, 429, 500, 502, 503 or 504 response.
* There is no timeout by default.
* The response body is read by its `Content-Type`: JSON is parsed, anything else is returned as a string, an empty body as `undefined`. A file response is returned as an `ArrayBuffer`.
* A path parameter that is empty, `.` or `..` is rejected before the request, because it would send the request to another endpoint.

The last argument of a method takes the options of a single request:

```
await defaultService.getSomething({ config: { timeout: '5s', retry: false } });
```

`config` takes the request options of the client, such as `timeout`, `retry`, `headers` and `signal`. The method sets `responseType`, `method` and the path itself: `responseType` is not accepted, `method` is ignored and `params` throws. A `query` in `config` replaces the query of the request, including an API key that is sent there. With `throwOnHttpError: false` a response outside 2xx resolves and `data` is its body, so check `ok` first.

The defaults of `HttpClientModule.forRoot()` in your application apply to the services as well. To set options for these services only, or to add interceptors, pass your own client. If it has a `baseUrl`, the `basePath` has to be on the same origin.

```
import { HttpClient } from '@nestjs/http-client';

ApiModule.forRoot(() => new Configuration({
    httpClient: new HttpClient({ timeout: '10s', retry: false }),
}))
```

A named client of `HttpClientModule` is passed the same way:

```
import { HttpClientModule, getHttpClientToken } from '@nestjs/http-client';
import type { HttpClient } from '@nestjs/http-client';

ApiModule.forRootAsync({
    imports: [HttpClientModule.register({ name: 'petstore', timeout: '10s' })],
    inject: [getHttpClientToken('petstore')],
    useFactory: (httpClient: HttpClient) => new Configuration({ httpClient }),
})
```

`@nestjs/http-client` is an ES module. An application compiled to CommonJS loads it with `require()`, which needs Node.js 20.19, 22.12 or later, and with `"module": "nodenext"` TypeScript 5.8 or later.

#### Using @nestjs/cli
First extend your `src/environments/*.ts` files by adding the corresponding base path:

```
export const environment = {
  production: false,
  API_BASE_PATH: 'http://127.0.0.1:8080'
};
```

In the src/app/app.module.ts:
```
import { BASE_PATH } from '@openapitools/typescript-nestjs-petstore';
import { environment } from '../environments/environment';

@Module({
  declarations: [
    AppComponent
  ],
  imports: [ ],
  providers: [
    {
      provide: 'BASE_PATH',
      useValue: environment.API_BASE_PATH
    }
  ]
})
export class AppModule { }
```
