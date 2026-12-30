import 'reflect-metadata';
import assert from 'node:assert/strict';
import { describe, it } from 'node:test';
import { HttpService } from '@nestjs/axios';
import { Module } from '@nestjs/common';
import type { DynamicModule } from '@nestjs/common';
import { NestFactory } from '@nestjs/core';
import type { InternalAxiosRequestConfig } from 'axios';
import { firstValueFrom } from 'rxjs';
import { ApiModule, Configuration, DefaultService } from '../../../builds/runtime-tests-axios';
import type { ConfigurationParameters } from '../../../builds/runtime-tests-axios';

/**
 * Starts a Nest application that imports the generated module. The requests stop at the axios adapter:
 * `HttpService` and axios run as they are, the adapter records the request and answers with `data`.
 */
async function createClient(apiModule: typeof ApiModule | DynamicModule, data?: unknown) {
    @Module({ imports: [apiModule] })
    class AppModule {}

    const app = await NestFactory.createApplicationContext(AppModule, { logger: false, abortOnError: false });
    const { axiosRef } = app.get(HttpService);
    const requests: InternalAxiosRequestConfig[] = [];
    axiosRef.defaults.adapter = async (config) => {
        requests.push(config);
        return { data: JSON.stringify(data), status: 200, statusText: 'OK', headers: {}, config };
    };
    return { api: app.get(DefaultService), axiosRef, requests };
}

function withConfiguration(parameters: ConfigurationParameters = {}) {
    return ApiModule.forRoot(() => new Configuration({ basePath: 'http://localhost', ...parameters }));
}

describe('httpClient=axios', () => {
    it('sends path and query parameters', async () => {
        const { api, axiosRef, requests } = await createClient(withConfiguration(), { id: 1, name: 'a' });

        const response = await firstValueFrom(api.getItem('a/b c', 'new', ['x', 'y']));

        assert.equal(requests[0].method, 'get');
        assert.equal(axiosRef.getUri(requests[0]), 'http://localhost/items/a%2Fb%20c?filter=new&tags=x&tags=y');
        assert.equal(requests[0].headers.get('Accept'), 'application/json');
        assert.equal(requests[0].data, undefined);
        assert.equal(response.status, 200);
        assert.deepEqual(response.data, { id: 1, name: 'a' });
    });

    it('sends a header parameter', async () => {
        const { api, axiosRef, requests } = await createClient(withConfiguration());

        await firstValueFrom(api.getItem('1', undefined, undefined, 'abc'));

        assert.equal(axiosRef.getUri(requests[0]), 'http://localhost/items/1');
        assert.equal(requests[0].headers.get('X-Request-Id'), 'abc');
    });

    it('sends every path parameter', async () => {
        const { api, axiosRef, requests } = await createClient(withConfiguration());

        // '$&' would be a pattern for String.replace(), if it were not encoded
        await firstValueFrom(api.getItemPart('a/b', '$&'));

        assert.equal(axiosRef.getUri(requests[0]), 'http://localhost/items/a%2Fb/parts/%24%26');
    });

    const dateTimes: [string, string, string][] = [
        ['a string', '2020-01-02T03:04:05+01:00', '2020-01-02T03%3A04%3A05%2B01%3A00'],
        // the parameters are typed as string, typeMappings DateTime=Date makes them a Date
        ['a Date', new Date('2020-01-02T03:04:05.006Z') as unknown as string, '2020-01-02T03%3A04%3A05.006Z'],
    ];
    for (const [kind, dateTime, sent] of dateTimes) {
        it(`sends date-time parameters given as ${kind}`, async () => {
            const { api, axiosRef, requests } = await createClient(withConfiguration());

            await firstValueFrom(api.getEvents(dateTime, dateTime));

            assert.equal(axiosRef.getUri(requests[0]), `http://localhost/events/${sent}?end=${sent}`);
        });
    }

    it('sends arrays with unique items as joined values', async () => {
        const { api, axiosRef, requests } = await createClient(withConfiguration());

        await firstValueFrom(api.addLabels(new Set(['a', 'b']), new Set(['c', 'd']), new Set(['e', 'f'])));

        assert.equal(axiosRef.getUri(requests[0]), 'http://localhost/labels?ids=a%2Cb');
        assert.equal(requests[0].headers.get('X-Scopes'), 'c,d');
        assert.equal(requests[0].data, 'labels=e%2Cf');
    });

    it('sends a JSON body', async () => {
        const { api, axiosRef, requests } = await createClient(withConfiguration(), { id: 1, name: 'a' });

        const response = await firstValueFrom(api.createItem({ name: 'a' }));

        assert.equal(requests[0].method, 'post');
        assert.equal(axiosRef.getUri(requests[0]), 'http://localhost/items');
        assert.equal(requests[0].headers.get('Content-Type'), 'application/json');
        assert.equal(requests[0].data, '{"name":"a"}');
        assert.deepEqual(response.data, { id: 1, name: 'a' });
    });

    it('sends form parameters when none of them is a file', async () => {
        const { api, axiosRef, requests } = await createClient(withConfiguration());

        await firstValueFrom(api.updateItemWithForm('1', 'a', 'b'));

        assert.equal(requests[0].method, 'post');
        assert.equal(axiosRef.getUri(requests[0]), 'http://localhost/items/1');
        assert.equal(requests[0].headers.get('Content-Type'), 'application/x-www-form-urlencoded;charset=utf-8');
        assert.equal(requests[0].data, 'name=a&status=b');
    });

    it('sends multipart form parameters when none of them is a file', async () => {
        const { api, requests } = await createClient(withConfiguration());

        await firstValueFrom(api.updateItemWithMultipartForm('1', 'a', 'b'));

        const data: unknown = requests[0].data;
        assert.ok(data instanceof FormData);
        assert.deepEqual([...data.entries()], [['name', 'a'], ['status', 'b']]);
    });

    it('sends a file in a multipart form', async () => {
        const { api, requests } = await createClient(withConfiguration());

        await firstValueFrom(api.uploadItemFile('1', new Blob(['abc'])));

        const file = requests[0].data.get('file');
        assert.ok(file instanceof Blob);
        assert.equal(await file.text(), 'abc');
    });

    it('sends the API key in its header', async () => {
        const { api, requests } = await createClient(withConfiguration({ apiKeys: { 'X-Api-Key': 'key' } }));

        await firstValueFrom(api.getWithApiKey());

        assert.equal(requests[0].headers.get('X-Api-Key'), 'key');
    });

    it('sends the user name and password as basic authentication', async () => {
        const { api, requests } = await createClient(withConfiguration({ username: 'user', password: 'pass' }));

        await firstValueFrom(api.getWithBasic());

        assert.equal(requests[0].headers.get('Authorization'), `Basic ${btoa('user:pass')}`);
    });

    const accessTokens: [string, NonNullable<ConfigurationParameters['accessToken']>][] = [
        ['a string', 'token'],
        ['a promise', Promise.resolve('token')],
        ['a function', () => 'token'],
        ['a function that returns a promise', async () => 'token'],
    ];
    for (const [kind, accessToken] of accessTokens) {
        it(`sends the access token given as ${kind}`, async () => {
            const { api, requests } = await createClient(withConfiguration({ accessToken }));

            await firstValueFrom(api.getWithBearer());

            assert.equal(requests[0].headers.get('Authorization'), 'Bearer token');
        });
    }

    it('prefers the access token to the user name and password', async () => {
        const { api, requests } = await createClient(withConfiguration({ username: 'user', password: 'pass', accessToken: 'token' }));

        await firstValueFrom(api.getWithBearerAndBasic());

        assert.equal(requests[0].headers.get('Authorization'), 'Bearer token');
    });

    it('sends a path parameter named accessToken together with the access token', async () => {
        const { api, axiosRef, requests } = await createClient(withConfiguration({ accessToken: 'token' }));

        await firstValueFrom(api.revokeToken('abc'));

        assert.equal(axiosRef.getUri(requests[0]), 'http://localhost/tokens/abc');
        assert.equal(requests[0].headers.get('Authorization'), 'Bearer token');
    });

    it('uses the server of the spec without a configuration', async () => {
        const { api, axiosRef, requests } = await createClient(ApiModule);

        await firstValueFrom(api.getItem('1'));

        assert.equal(axiosRef.getUri(requests[0]), 'http://api.test/items/1');
    });

    it('takes the configuration from forRootAsync', async () => {
        @Module({ providers: [{ provide: 'BASE_PATH', useValue: 'http://async.test' }], exports: ['BASE_PATH'] })
        class SettingsModule {}

        const { api, axiosRef, requests } = await createClient(ApiModule.forRootAsync({
            imports: [SettingsModule],
            inject: ['BASE_PATH'],
            useFactory: (basePath: string) => new Configuration({ basePath }),
        }));

        await firstValueFrom(api.getItem('1'));

        assert.equal(axiosRef.getUri(requests[0]), 'http://async.test/items/1');
    });

    it('lets config override the request', async () => {
        const { api, requests } = await createClient(withConfiguration());

        await firstValueFrom(api.getItem('1', undefined, undefined, 'abc', { config: { timeout: 5, headers: { 'X-Request-Id': 'def' } } }));

        assert.equal(requests[0].timeout, 5);
        assert.equal(requests[0].headers.get('X-Request-Id'), 'def');
        assert.equal(requests[0].headers.get('Accept'), 'application/json');
    });
});
