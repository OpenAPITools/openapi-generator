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
  end

  it 'keeps additional keys that look like Ruby operators' do
    extras = { '=' => 'equal', '!' => 'bang', '<' => 'less', '>' => 'greater' }

    expect(described_class.new(**extras).to_hash).to eq(extras)
  end

  it 'gives declared fields precedence over additional keys with the same JSON name' do
    shape = described_class.new(kind: 'round', additional_properties: { kind: 'square', size: 'big' })

    expect(ObjectQuery::Serializable.serialize([shape])).to eq([{ 'kind' => 'round', 'size' => 'big' }])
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
