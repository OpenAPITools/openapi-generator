var assert = require('assert');
var Pet = require('../src/index').Pet;

describe('generated enum validation', function() {
  it('accepts allowed values and omitted optional properties', function() {
    ['available', 'pending', 'sold'].forEach(function(status) {
      assert.strictEqual(Pet.validateJSON({name: 'pet', photoUrls: [], status: status}), true);
    });
    assert.strictEqual(Pet.validateJSON({name: 'pet', photoUrls: []}), true);
  });

  it('preserves boxed string compatibility', function() {
    ['available', 'pending', 'sold'].forEach(function(status) {
      assert.strictEqual(Pet.validateJSON({name: 'pet', photoUrls: [], status: new String(status)}), true);
    });
    assert.throws(function() { Pet.validateJSON({name: 'pet', photoUrls: [], status: new String('unknown')}); }, /Invalid enum value/);
  });

  it('rejects excluded, empty and null values for a non-nullable enum', function() {
    ['unknown', '', null].forEach(function(status) {
      assert.throws(function() { Pet.validateJSON({name: 'pet', photoUrls: [], status: status}); }, /Invalid enum value/);
    });
  });
});
