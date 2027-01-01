# frozen_string_literal: true

module DatePolymorphism
  # The single HTTP choke-point. Every operation goes through `call`.
  class Connection
    def initialize(configuration)
      @configuration = configuration
      # Force a trailing slash so a base_url that itself carries a path prefix
      # (e.g. "https://api.ovh.com/1.0") is preserved: request paths are made
      # relative (their leading slash is stripped in #call) and resolved against it.
      base = configuration.base_url
      base += '/' unless base.end_with?('/')
      # `ssl` belongs to the connection options and not to `configure_faraday`: Faraday settles
      # TLS when it builds the connection, so a middleware could never supply it.
      @faraday = Faraday.new(url: base, ssl: configuration.ssl) do |conn|
        configuration.configure_faraday(conn)
      end
    end

    # `body` (JSON) and `form` (urlencoded/multipart) are mutually exclusive -- an
    # operation has either a request body or form params, never both.
    def call(method, path, type: nil, auth: [], query: {}, headers: {}, body: nil, form: nil)
      # Faraday's `run_request` only accepts lowercase method symbols; api.mustache
      # emits the readable uppercase form (e.g. `:GET`), so normalize it here.
      method = method.to_s.downcase.to_sym
      # Make the path relative so Faraday resolves it against the (slash-terminated)
      # base_url without discarding any base path prefix.
      path = path.sub(%r{\A/+}, '')
      request_headers = merge_headers(headers)
      request_query = query.compact.transform_keys(&:to_s)
      # Only the auth schemes the operation actually declares are applied, so credentials
      # never leak to endpoints with `security: []` nor stack conflicting Authorization
      # headers on operations that accept only one of several schemes.
      @configuration.apply_auth(request_headers, request_query, auth)
      request_body =
        if form
          wrap_form(form)
        else
          # Pin the content type ourselves so the `:multipart`/`:url_encoded` request
          # middlewares (registered ahead of `:json` in Configuration#configure_faraday
          # so form calls can be encoded before `:json` sees them) do not mistake a
          # plain JSON Hash/Array body for a form payload -- both only skip a request
          # once its Content-Type is set to something other than what they handle.
          request_headers['Content-Type'] ||= 'application/json' unless body.nil?
          serialize_body(body)
        end

      response = @faraday.run_request(method, path, request_body, request_headers) do |req|
        req.options.params_encoder = QueryParams
        req.params.update(encode_query(request_query))
      end
      unless response.success?
        decode_error_body(response)
        raise ApiError.from(response)
      end

      Response.new(data: deserialize(response.body, type), status: response.status, headers: response.headers)
    rescue Faraday::Error => e
      # Ruby sets #cause automatically to `e` when raising inside a rescue block.
      raise ApiError, e.message
    end

    private

    def serialize_body(body)
      return nil if body.nil?

      body.respond_to?(:to_body) ? body.to_body : body
    end

    def merge_headers(headers)
      headers.compact.transform_keys(&:to_s)
    end

    # An Array left in the query is an exploded one: QueryParams#encode repeats its name for
    # each item, unless `query_array_encoding` asks for one comma-separated value (`:csv`) or
    # for bracketed names (`:brackets`, `?tags[]=a&tags[]=b`).
    def encode_query(query)
      bracket_arrays(
        query.compact.each_with_object({}) do |(k, v), out|
          out[k.to_s] = v.is_a?(Array) ? @configuration.encode_array(v) : v
        end
      )
    end

    # Drops nil form values and wraps bare IO-like values (e.g. a plain `File.open(...)`)
    # in a `Faraday::Multipart::FilePart` so the `:multipart` middleware's file
    # detection (which looks for `:content_type`, not `:read`) can see them. Values
    # that are already a FilePart/UploadIO (they respond to `:content_type`) or plain
    # scalars pass through untouched; the `:multipart`/`:url_encoded` middlewares
    # decide for themselves (based on whether any part looks like a file) which
    # encoding to apply. A url-encoded body goes through QueryParams#encode, like the query,
    # so `query_array_encoding = :brackets` applies to it too; a multipart one does not.
    def wrap_form(form)
      wrapped = form.compact.transform_values do |v|
        next v if !v.respond_to?(:read) || v.respond_to?(:content_type)

        Faraday::Multipart::FilePart.new(v, 'application/octet-stream')
      end
      wrapped.each_value.any? { |v| v.respond_to?(:content_type) } ? wrapped : bracket_arrays(wrapped)
    end

    # `query_array_encoding = :brackets`: every Array that QueryParams#encode would send flat
    # goes under a Rack-style `name[]` key instead. Arrays of objects already get brackets.
    def bracket_arrays(params)
      return params unless @configuration.query_array_encoding == :brackets

      params.to_h do |key, value|
        flat = value.is_a?(Array) && QueryParams.encoder_for(value) == Faraday::FlatParamsEncoder
        flat ? ["#{key}[]", value] : [key, value]
      end
    end

    # `ApiError#body` is the decoded value (not the raw JSON string) of a JSON error response;
    # the body of an error response with any other content type is left untouched.
    def decode_error_body(response)
      body = response.body
      content_type = response.headers['Content-Type'].to_s.split(';', 2).first
      return unless body.is_a?(String) && content_type&.match?(/\bjson$/)

      response.env.body = parse_json(body)
    end

    # Decodes a JSON body, `nil` when it is blank. A body that is not valid JSON (plain text,
    # HTML from a misbehaving proxy, ...) must not escape the single ApiError contract.
    def parse_json(body)
      body.strip.empty? ? nil : JSON.parse(body)
    rescue JSON::ParserError => e
      raise ApiError, "invalid JSON in response body: #{e.message}"
    end

    def deserialize(body, type)
      data = body.is_a?(String) ? parse_json(body) : body
      return data if data.nil? || type.nil?

      if type.respond_to?(:from_hash)
        type.from_hash(data)
      elsif type.respond_to?(:build)
        type.build(data)
      elsif type.is_a?(Array) && type.first.respond_to?(:from_hash) && data.is_a?(Array)
        data.map { |el| type.first.from_hash(el) }
      elsif type.is_a?(Array) && type.first.respond_to?(:build) && data.is_a?(Array)
        data.map { |el| type.first.build(el) }
      else
        data
      end
    end
  end
end
