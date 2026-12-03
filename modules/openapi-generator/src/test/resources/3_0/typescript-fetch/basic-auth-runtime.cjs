const assert = require('assert');
const path = require('path');
const { encodeBasicAuth } = require(path.join(process.argv[2], 'runtime.js'));

assert.strictEqual(encodeBasicAuth('ascii', 'password'), 'YXNjaWk6cGFzc3dvcmQ=');
assert.strictEqual(
    encodeBasicAuth('\u00c5\u00c4\u00d6-test', 'password\u00c5\u00c4\u00d6'),
    'w4XDhMOWLXRlc3Q6cGFzc3dvcmTDhcOEw5Y='
);
assert.strictEqual(encodeBasicAuth('\u0142', '\u20ac'), 'xYI64oKs');
console.log('Basic auth runtime checks passed');
