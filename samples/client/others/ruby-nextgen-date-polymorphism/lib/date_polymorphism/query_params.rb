# frozen_string_literal: true

module DatePolymorphism
  # Serializes object and array query parameters according to their OpenAPI `style` and
  # `explode`. Each serializer returns the query entries the parameter contributes, as a
  # Hash; an omitted (nil) parameter contributes none. The module is also the query
  # encoder of every request (`encode` / `decode`, see Connection#call).
  module QueryParams
    module_function

    # `style: form` with `explode: false` (`delimiter` ','), `style: spaceDelimited` (' ')
    # or `style: pipeDelimited` ('|'): one entry under the parameter name, holding the items
    # in turn (`?tags=a,b`). An empty array is sent as an empty value (`?tags=`), as OpenAPI
    # specifies; it defines no such form for a nested object or array, so those are rejected.
    def delimited(name, value, delimiter)
      return {} if value.nil?
      raise ArgumentError, "#{name} must be an Array, got #{value.class}" unless value.is_a?(Array)

      value.each do |item|
        next unless item.is_a?(Hash) || item.is_a?(Array) || item.respond_to?(:to_hash)

        raise ArgumentError, "#{name} items must be scalars, got #{item.class}"
      end
      { name => value.join(delimiter) }
    end

    # Query encoder handed to Faraday. A Hash value keeps Faraday's nested encoding, which
    # `style: deepObject` relies on (`?filter[tld]=com`). Any other value is encoded flat,
    # so an exploded array repeats its name for each item (`?tags=a&tags=b`, OpenAPI's
    # `style: form, explode: true`) instead of Faraday's default `?tags[]=a&tags[]=b`.
    def encode(params)
      return nil if params.nil?

      pairs = params.to_hash.map { |key, value| [key.to_s, value] }
      pairs.sort_by!(&:first) if Faraday::NestedParamsEncoder.sort_params
      pairs.map { |key, value| encoder_for(value).encode(key => value) }.join('&')
    end

    def decode(query)
      Faraday::NestedParamsEncoder.decode(query)
    end

    # Faraday's nested encoder for a Hash, or an array that holds one (OpenAPI defines no
    # query form for those, so they keep the encoding they always had); the flat one otherwise.
    def encoder_for(value)
      nested =
        value.is_a?(Hash) ||
        (value.is_a?(Array) && value.any? { |item| item.is_a?(Hash) || item.is_a?(Array) })
      nested ? Faraday::NestedParamsEncoder : Faraday::FlatParamsEncoder
    end

    # `style: form, explode: true`: every property is a query entry of its own
    # (`?tld=com&size=big`) and the parameter name does not appear.
    def explode(name, value)
      properties(name, value)
    end

    # `style: form, explode: false`: one entry under the parameter name, holding the
    # property names and values in turn (`?filter=tld,com,size,big`). OpenAPI defines no
    # such form for a nested object or array, so those are rejected.
    def join(name, value)
      pairs = properties(name, value)
      pairs.each do |key, property|
        next unless property.is_a?(Hash) || property.is_a?(Array)

        raise ArgumentError, "#{name}.#{key} must be a scalar with explode: false, got #{property.class}"
      end
      pairs.empty? ? {} : { name => pairs.flatten.join(',') }
    end

    # `style: deepObject`: the properties stay nested under the parameter name, which
    # Faraday renders with brackets (`?filter[tld]=com`).
    def deep_object(name, value)
      pairs = properties(name, value)
      pairs.empty? ? {} : { name => pairs }
    end

    # `content: application/json`: one entry under the parameter name, holding the whole
    # value encoded as JSON (`?filter={"tld":"com"}`). Models come out under their JSON
    # names, and a nil entry of a Hash or an Array is kept as JSON `null`.
    def json(name, value)
      return {} if value.nil?

      { name => JSON.generate(plain(value, compact: false)) }
    end

    # The non-nil properties of `value` (`plain` drops the nil ones), keyed by String. A model is read through its
    # `to_hash`, so its declared attributes come out under their JSON names; so are the
    # models nested in the properties.
    def properties(name, value)
      return {} if value.nil?

      hash = plain(value)
      raise ArgumentError, "#{name} must be a Hash or a model, got #{value.class}" unless hash.is_a?(Hash)

      hash.transform_keys(&:to_s)
    end

    # `value` with every model in it, at any depth, replaced by its `to_hash`, and the nil
    # entries of every Hash dropped unless `compact` is false. A value whose `to_hash` is not
    # a Hash is left as it is.
    def plain(value, compact: true)
      return value.map { |item| plain(item, compact: compact) } if value.is_a?(Array)
      return value unless value.respond_to?(:to_hash)

      hash = value.to_hash
      return value unless hash.is_a?(Hash)

      (compact ? hash.compact : hash).transform_values { |item| plain(item, compact: compact) }
    end
  end
end
