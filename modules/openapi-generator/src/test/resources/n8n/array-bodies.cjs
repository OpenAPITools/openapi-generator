const assert = require('node:assert/strict');
const { N8nNodesArraysApi } = require('./dist/nodes/N8nNodesArraysApi/N8nNodesArraysApi.node.js');

const node = new N8nNodesArraysApi();

async function request(resource, items) {
    const params = { resource, operation: resource.toLowerCase() + 'Array', Items_inner: items };
    const [[options]] = await node.execute.call({
        getInputData: () => [{ json: {} }],
        getNodeParameter: name => params[name],
        helpers: {
            httpRequest: async options => options,
            returnJsonArray: results => results,
        },
    });
    return options;
}

async function checkBodies() {
    assert.deepEqual((await request('Required', [])).body, []);
    assert.equal(Object.hasOwn(await request('Optional', []), 'body'), false);
    const items = [{ id: 1 }];
    for (const resource of ['Required', 'Optional']) {
        assert.deepEqual((await request(resource, items)).body, items);
    }
}

checkBodies().catch(error => {
    console.error(error);
    process.exitCode = 1;
});
