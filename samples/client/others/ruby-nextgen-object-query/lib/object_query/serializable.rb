# frozen_string_literal: true

module ObjectQuery
  # Shared serialization for all models. Models declare their attributes via the
  # `attribute` DSL (see Validations); this reads the resulting attribute table.
  module Serializable
    def to_hash
      Serializable.model_hash(self)
    end

    def self.model_hash(model, entries = nil)
      result = model.class.openapi_attributes.each_with_object({}) do |(name, attr), hash|
        value = model.public_send(name)
        next if value.nil? && !attr[:required]

        hash[attr[:json_key]] = serialize(value)
      end
      # Only nested Hash models previously sent explicit entries. Keep them out of
      # top-level bodies and query parameters. Declared fields win over entries,
      # and entries win over additional properties with the same JSON key.
      if entries && !entries.empty?
        explicit = serialize(entries.transform_keys(&:to_s))
        result.merge!(explicit) { |_key, declared, _entry| declared }
      end
      if model.respond_to?(:additional_properties) && model.additional_properties && !model.additional_properties.empty?
        extras = serialize(model.additional_properties).transform_keys(&:to_s)
        result.merge!(extras) { |_key, existing, _extra| existing }
      end
      result
    end

    def to_body
      to_hash
    end

    def to_json(*args)
      to_hash.to_json(*args)
    end

    def to_s
      to_hash.to_s
    end

    def ==(other)
      other.is_a?(self.class) && to_hash == other.to_hash
    end
    alias eql? ==

    def hash
      to_hash.hash
    end

    def self.serialize(value)
      case value
      when Array then value.map { |v| serialize(v) }
      when Hash
        value.is_a?(Serializable) ? model_hash(value, { **value }) : value.transform_values { |v| serialize(v) }
      else value.respond_to?(:to_hash) ? value.to_hash : value
      end
    end
  end
end
