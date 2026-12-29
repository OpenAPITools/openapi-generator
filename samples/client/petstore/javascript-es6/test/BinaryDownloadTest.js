var assert = require('assert');
var http = require('http');
var sdk = require('../src/index');

describe('binary download', function() {
  var server, api, payload;
  beforeEach(function(done) {
    server = http.createServer(function(req, res) {
      res.writeHead(200, {'Content-Type': 'application/octet-stream'});
      res.end(payload);
    });
    server.listen(0, '127.0.0.1', function() {
      api = new sdk.FakeApi(new sdk.ApiClient('http://127.0.0.1:' + server.address().port));
      done();
    });
  });
  afterEach(function(done) { server.close(done); });
  function download() { return new Promise(function(resolve, reject) { api.downloadBinary(function(error, data) { if (error) reject(error); else resolve(data); }); }); }
  it('preserves arbitrary binary bytes without a global File constructor', async function() {
    payload = Buffer.from([0, 128, 255, 13, 10]);
    var originalFile = global.File;
    try {
      delete global.File;
      assert.deepStrictEqual(await download(), payload);
    } finally {
      if (originalFile !== undefined) global.File = originalFile;
    }
  });
  it('preserves an empty binary response', async function() {
    payload = Buffer.alloc(0);
    assert.deepStrictEqual(await download(), payload);
  });
});
