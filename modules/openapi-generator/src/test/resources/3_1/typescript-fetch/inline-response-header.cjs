const assert = require('node:assert/strict');
const { DefaultApi } = require(process.argv[2]);
const api = new DefaultApi();
const response = new Response(null, { headers: {
    'X-Choice': '"example"',
    'X-Only': 'null',
    'X-Only-Ref': 'null',
    'X-Anything': 'null',
    'X-Shared': 'false',
    'X-Problem': '"detail"',
} });

assert.equal(api.parseReadXChoiceHeader(response), 'example');
assert.equal(api.parseReadXOnlyHeader(response), null);
assert.equal(api.parseReadXOnlyRefHeader(response), null);
assert.equal(api.parseReadXAnythingHeader(response), null);
response.headers.set('X-Only-Ref', '1');
assert.throws(() => api.parseReadXOnlyRefHeader(response));
assert.equal(api.parseReadXSharedHeader(response), false);
assert.equal(api.parseReadXProblemHeader(response), 'detail');
assert.equal(api.parseReadXOtherHeader, undefined);
response.headers.set('X-Only', '1');
assert.throws(() => api.parseReadXOnlyHeader(response));
