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
}

test().catch(error => {
    console.error(error);
    process.exitCode = 1;
});
