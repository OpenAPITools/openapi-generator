var assert = require('assert');
var Pet = require('../src/index').Pet;

describe('generated enum validation', function() {
  it('accepts allowed values and omitted optional properties', function() {
    assert.strictEqual(Pet.validateJSON({name: 'pet', photoUrls: [], status: 'available'}), true);
    assert.strictEqual(Pet.validateJSON({name: 'pet', photoUrls: []}), true);
  });

  it('rejects excluded, empty and null values for a non-nullable enum', function() {
    ['unknown', '', null].forEach(function(status) {
      assert.throws(function() { Pet.validateJSON({name: 'pet', photoUrls: [], status: status}); }, /Invalid enum value/);
    });
  });
});
