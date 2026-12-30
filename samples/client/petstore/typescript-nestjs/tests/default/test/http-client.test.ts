import 'reflect-metadata';
import assert from 'node:assert/strict';
import { describe, it } from 'node:test';
import type { TestContext } from 'node:test';
import { Module } from '@nestjs/common';
import type { DynamicModule } from '@nestjs/common';
import { NestFactory } from '@nestjs/core';
import { ApiModule, Configuration, DefaultService } from '../../../builds/runtime-tests-http-client';
import type { ConfigurationParameters } from '../../../builds/runtime-tests-http-client';

/**
 * Starts a Nest application that imports the generated module. The requests stop at `fetch`:
 * `HttpClient` runs as it is, the replaced `fetch` records the request and answers with `data`.
 */
async function createClient(t: TestContext, apiModule: typeof ApiModule | DynamicModule, data?: unknown) {
    @Module({ imports: [apiModule] })
    class AppModule {}

    const app = await NestFactory.createApplicationContext(AppModule, { logger: false, abortOnError: false });
    const requests: Request[] = [];
    t.mock.method(globalThis, 'fetch', async (input: URL, init: RequestInit) => {
        requests.push(new Request(input, init));
        return data === undefined ? new Response(null) : Response.json(data);
    });
    return { api: app.get(DefaultService), requests };
}

function withConfiguration(parameters: ConfigurationParameters = {}) {
    return ApiModule.forRoot(() => new Configuration({ basePath: 'http://localhost', ...parameters }));
}

describe('httpClient=http-client', () => {
    it('sends path and query parameters', async (t) => {
        const { api, requests } = await createClient(t, withConfiguration(), { id: 1, name: 'a' });

        const response = await api.getItem('a/b c', 'new', ['x', 'y']);

        assert.equal(requests[0].method, 'GET');
        assert.equal(requests[0].url, 'http://localhost/items/a%2Fb%20c?filter=new&tags=x&tags=y');
        assert.equal(requests[0].headers.get('Accept'), 'application/json');
        assert.equal(requests[0].body, null);
        assert.equal(response.status, 200);
        assert.deepEqual(response.data, { id: 1, name: 'a' });
    });

    it('sends a header parameter', async (t) => {
        const { api, requests } = await createClient(t, withConfiguration());

        await api.getItem('1', undefined, undefined, 'abc');

        assert.equal(requests[0].url, 'http://localhost/items/1');
        assert.equal(requests[0].headers.get('X-Request-Id'), 'abc');
    });

    it('sends every path parameter', async (t) => {
        const { api, requests } = await createClient(t, withConfiguration());

        // '$&' would be a pattern for String.replace(), if it were not encoded
        await api.getItemPart('a/b', '$&');

        assert.equal(requests[0].url, 'http://localhost/items/a%2Fb/parts/%24%26');
    });

    const dateTimes: [string, string, string][] = [
        ['a string', '2020-01-02T03:04:05+01:00', '2020-01-02T03%3A04%3A05%2B01%3A00'],
        // the parameters are typed as string, typeMappings DateTime=Date makes them a Date
        ['a Date', new Date('2020-01-02T03:04:05.006Z') as unknown as string, '2020-01-02T03%3A04%3A05.006Z'],
    ];
    for (const [kind, dateTime, sent] of dateTimes) {
        it(`sends date-time parameters given as ${kind}`, async (t) => {
            const { api, requests } = await createClient(t, withConfiguration());

            await api.getEvents(dateTime, dateTime);

            assert.equal(requests[0].url, `http://localhost/events/${sent}?end=${sent}`);
        });
    }

    it('sends arrays with unique items as joined values', async (t) => {
        const { api, requests } = await createClient(t, withConfiguration());

        await api.addLabels(new Set(['a', 'b']), new Set(['c', 'd']), new Set(['e', 'f']));

        assert.equal(requests[0].url, 'http://localhost/labels?ids=a%2Cb');
        assert.equal(requests[0].headers.get('X-Scopes'), 'c,d');
        assert.equal(await requests[0].text(), 'labels=e%2Cf');
    });

    it('sends a JSON body', async (t) => {
        const { api, requests } = await createClient(t, withConfiguration(), { id: 1, name: 'a' });

        const response = await api.createItem({ name: 'a' });

        assert.equal(requests[0].method, 'POST');
        assert.equal(requests[0].url, 'http://localhost/items');
        assert.equal(requests[0].headers.get('Content-Type'), 'application/json');
        assert.equal(await requests[0].text(), '{"name":"a"}');
        assert.deepEqual(response.data, { id: 1, name: 'a' });
    });

    it('sends form parameters when none of them is a file', async (t) => {
        const { api, requests } = await createClient(t, withConfiguration());

        await api.updateItemWithForm('1', 'a', 'b');

        assert.equal(requests[0].method, 'POST');
        assert.equal(requests[0].url, 'http://localhost/items/1');
        assert.equal(requests[0].headers.get('Content-Type'), 'application/x-www-form-urlencoded;charset=UTF-8');
        assert.equal(await requests[0].text(), 'name=a&status=b');
    });

    it('sends multipart form parameters when none of them is a file', async (t) => {
        const { api, requests } = await createClient(t, withConfiguration());

        await api.updateItemWithMultipartForm('1', 'a', 'b');

        assert.match(requests[0].headers.get('Content-Type') ?? '', /^multipart\/form-data; boundary=/);
        const data = await requests[0].formData();
        assert.deepEqual([...data.entries()], [['name', 'a'], ['status', 'b']]);
    });

    it('sends a file in a multipart form', async (t) => {
        const { api, requests } = await createClient(t, withConfiguration());

        await api.uploadItemFile('1', new Blob(['abc']));

        const file = (await requests[0].formData()).get('file');
        assert.ok(file instanceof Blob);
        assert.equal(await file.text(), 'abc');
    });

    it('sends the API key in its header', async (t) => {
        const { api, requests } = await createClient(t, withConfiguration({ apiKeys: { 'X-Api-Key': 'key' } }));

        await api.getWithApiKey();

        assert.equal(requests[0].headers.get('X-Api-Key'), 'key');
    });

    it('sends the user name and password as basic authentication', async (t) => {
        const { api, requests } = await createClient(t, withConfiguration({ username: 'user', password: 'pass' }));

        await api.getWithBasic();

        assert.equal(requests[0].headers.get('Authorization'), `Basic ${btoa('user:pass')}`);
    });

    const accessTokens: [string, NonNullable<ConfigurationParameters['accessToken']>][] = [
        ['a string', 'token'],
        ['a promise', Promise.resolve('token')],
        ['a function', () => 'token'],
        ['a function that returns a promise', async () => 'token'],
    ];
    for (const [kind, accessToken] of accessTokens) {
        it(`sends the access token given as ${kind}`, async (t) => {
            const { api, requests } = await createClient(t, withConfiguration({ accessToken }));

            await api.getWithBearer();

            assert.equal(requests[0].headers.get('Authorization'), 'Bearer token');
        });
    }

    it('prefers the access token to the user name and password', async (t) => {
        const { api, requests } = await createClient(t, withConfiguration({ username: 'user', password: 'pass', accessToken: 'token' }));

        await api.getWithBearerAndBasic();

        assert.equal(requests[0].headers.get('Authorization'), 'Bearer token');
    });

    it('sends a path parameter named accessToken together with the access token', async (t) => {
        const { api, requests } = await createClient(t, withConfiguration({ accessToken: 'token' }));

        await api.revokeToken('abc');

        assert.equal(requests[0].url, 'http://localhost/tokens/abc');
        assert.equal(requests[0].headers.get('Authorization'), 'Bearer token');
    });

    it('uses the server of the spec without a configuration', async (t) => {
        const { api, requests } = await createClient(t, ApiModule);

        await api.getItem('1');

        assert.equal(requests[0].url, 'http://api.test/items/1');
    });

    it('takes the configuration from forRootAsync', async (t) => {
        @Module({ providers: [{ provide: 'BASE_PATH', useValue: 'http://async.test' }], exports: ['BASE_PATH'] })
        class SettingsModule {}

        const { api, requests } = await createClient(t, ApiModule.forRootAsync({
            imports: [SettingsModule],
            inject: ['BASE_PATH'],
            useFactory: (basePath: string) => new Configuration({ basePath }),
        }));

        await api.getItem('1');

        assert.equal(requests[0].url, 'http://async.test/items/1');
    });

    it('lets config override the request', async (t) => {
        const { api, requests } = await createClient(t, withConfiguration());

        await api.getItem('1', undefined, undefined, 'abc', { config: { redirect: 'error', headers: { 'x-request-id': 'def' } } });

        assert.equal(requests[0].redirect, 'error');
        assert.equal(requests[0].headers.get('X-Request-Id'), 'def');
        assert.equal(requests[0].headers.get('Accept'), 'application/json');
    });
});
