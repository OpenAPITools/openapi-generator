const assert = require('assert');
const path = require('path');
const { encodeBasicAuth } = require(path.join(process.argv[2], 'runtime.js'));

const cases = [
    ['ascii', 'password', 'YXNjaWk6cGFzc3dvcmQ='],
    ['\u00c5\u00c4\u00d6-test', 'password\u00c5\u00c4\u00d6', 'w4XDhMOWLXRlc3Q6cGFzc3dvcmTDhcOEw5Y='],
    ['\u0142', '\u20ac', 'xYI64oKs'],
    ['\ud83d\ude00', 'x', '8J+YgDp4'],
    ['\ud800', 'x', '77+9Ong='],
    ['x', '\udc00', 'eDrvv70=']
];

function assertEncodings(encoder) {
    for (const [username, password, expected] of cases) {
        assert.strictEqual(encodeBasicAuth(username, password), expected, encoder);
    }
}

assertEncodings('TextEncoder');
const textEncoder = Object.getOwnPropertyDescriptor(globalThis, 'TextEncoder');
Object.defineProperty(globalThis, 'TextEncoder', { ...textEncoder, value: undefined });
try {
    assertEncodings('UTF-8 fallback');
} finally {
    Object.defineProperty(globalThis, 'TextEncoder', textEncoder);
}
console.log('Basic auth runtime checks passed');
