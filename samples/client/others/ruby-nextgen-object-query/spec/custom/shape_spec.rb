# frozen_string_literal: true

require 'spec_helper'

RSpec.describe ObjectQuery::Models::Shape do
  it 'keeps declared and additional properties in nested objects and arrays' do
    shape = described_class.new(kind: 'round', size: 'big')
    data = { 'kind' => 'round', 'size' => 'big' }

    expect(ObjectQuery::Serializable.serialize({ shape: shape, shapes: [shape] }))
      .to eq(shape: data, shapes: [data])
  end

  it 'keeps extra keys that match Hash setters' do
    shape = described_class.new(default: 'x', default_proc: 'y')

    expect(shape.to_hash).to eq('default' => 'x', 'default_proc' => 'y')
    expect(shape[:missing]).to be_nil
  end

  it 'checks both model attributes and Hash entries for emptiness' do
    expect(described_class.new).to be_empty
    expect(described_class.new(kind: 'round')).not_to be_empty
    expect(described_class.new(size: 'big')).not_to be_empty
  end

  it 'preserves nested Hash entries but gives model properties precedence' do
    shape = described_class.new(kind: 'round')
    shape[:kind] = 'square'
    shape['size'] = 'big'

    expect(ObjectQuery::Serializable.serialize(shape)).to eq('kind' => 'round', 'size' => 'big')
  end

  it 'round-trips additional properties without setting optional fields' do
    shape = described_class.from_hash('size' => 'big')

    expect(ObjectQuery::Serializable.serialize([shape])).to eq([{ 'size' => 'big' }])
  end

  it 'serializes fields whose names are also Ruby methods' do
    model = Class.new(described_class) do
      attribute :method, type: 'String'
      attribute :transform_values, type: 'String', json_key: 'transformValues'
    end
    shape = model.new(method: 'get', transform_values: 'x')

    expect(ObjectQuery::Serializable.serialize(shape)).to eq('method' => 'get', 'transformValues' => 'x')
  end
end
