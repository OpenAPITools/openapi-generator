const assert = require('node:assert/strict');
const { Configuration, DefaultApi } = require(process.argv[2]);

async function test() {
    const data = new Uint8Array([0, 255]);
    const metadata = { path: '/file', size: 2 };
    const value = JSON.stringify(metadata);
    const headers = { 'x-JSON-result': value, 'X-Vendor-Json-Result': value };
    const api = new DefaultApi(new Configuration({
        fetchApi: async () => new Response(data, { headers }),
    }));
    const { raw } = await api.downloadFileRaw();
    assert.deepEqual(api.parseDownloadFileXJsonResultHeader(raw), metadata);
    assert.deepEqual(api.parseDownloadFileXVendorJsonResultHeader(raw), metadata);
    assert.equal(api.parseDownloadFileXWhenHeader(raw), undefined);
    assert.throws(() => api.parseGetHeaderMetadataXJsonResultHeader(raw));
    assert.equal(raw.headers.get('X-Json-Result'), value);
    assert.equal(raw.bodyUsed, false);
    assert.deepEqual(new Uint8Array(await raw.arrayBuffer()), data);
    for (const invalid of ['null', '{', value + ', ' + value]) {
        const response = new Response(null, { headers: { 'X-Json-Result': invalid } });
        assert.throws(() => api.parseDownloadFileXJsonResultHeader(response));
    }
    const result = (status, value) => new Response(null, { status, headers: { 'x-value': value } });
    assert.equal(api.parseReadXValue200Header(result(200, '"ok"')), 'ok');
    assert.throws(() => api.parseReadXValue200Header(new Response()));
    assert.equal(api.parseReadXValue2XXHeader(result(201, 'null')), null);
    assert.equal(api.parseReadXValue2XXHeader(result(201, '3')), 3);
    for (const status of [200, 204]) {
        assert.throws(() => api.parseReadXValue2XXHeader(result(status, '3')));
    }
    for (const status of [200, 201, 204]) {
        assert.throws(() => api.parseReadXValueDefaultHeader(result(status, 'true')));
    }
    assert.equal(api.parseReadXValueDefaultHeader(result(404, 'true')), true);
}

test().catch(error => {
    console.error(error);
    process.exitCode = 1;
});
