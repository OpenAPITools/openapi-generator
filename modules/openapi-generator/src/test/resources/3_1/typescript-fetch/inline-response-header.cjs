const assert = require('node:assert/strict');
const { DefaultApi } = require(process.argv[2]);
const api = new DefaultApi();
api.readRequestOpts({xArg: {test: 1}, xProblemArg: {test: 2}}).then(({headers}) => {
    assert.equal(headers['X-Arg'], '{"test":1}');
    assert.equal(headers['X-Problem-Arg'], '{"test":2}');
});
const response = new Response(null, { headers: {
    'X-Blocked': 'null',
    'X-Choice': '"example"',
    'X-Only': 'null',
    'X-Only-Ref': 'null',
    'X-Anything': 'null',
    'X-Free': '{"ok":true}',
    'X-Repeat': 'null',
    'X-Map': '{"items":["a","b"]}',
    'X-Shared': 'false',
    'X-Problem': '"detail"',
} });

assert.equal(api.parseReadXChoiceHeader(response), 'example');
assert.equal(api.parseReadXOnlyHeader(response), null);
assert.throws(() => api.parseReadXBlockedHeader(response));
assert.equal(api.parseReadXOnlyRefHeader(response), null);
assert.equal(api.parseReadXAnythingHeader(response), null);
assert.deepEqual(api.parseReadXFreeHeader(response), {ok: true});
assert.equal(api.parseReadXRepeatHeader(response), null);
response.headers.set('X-Repeat', '42');
assert.throws(() => api.parseReadXRepeatHeader(response));
assert.deepEqual(api.parseReadXMapHeader(response), {items: new Set(['a', 'b'])});
response.headers.set('X-Only-Ref', '1');
assert.throws(() => api.parseReadXOnlyRefHeader(response));
assert.equal(api.parseReadXSharedHeader(response), false);
assert.equal(api.parseReadXProblemHeader(response), 'detail');
assert.equal(api.parseReadXOtherHeader, undefined);
response.headers.set('X-Only', '1');
assert.throws(() => api.parseReadXOnlyHeader(response));
