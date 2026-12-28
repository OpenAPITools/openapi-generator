# frozen_string_literal: true

module ObjectQuery
  module Api
    class Things
      def initialize(connection)
        @connection = connection
      end

      def list(filter:, default_filter: nil, flat_filter: nil, deep_filter: nil, limit: nil, tags: nil, exploded_tags: nil, form_tags: nil, space_tags: nil, pipe_tags: nil, default_pipe_tags: nil, content_filter: nil, content_tags: nil, content_color: nil, content_name: nil, vendor_filter: nil, patch_filter: nil)
        raise ArgumentError, 'filter is required' if filter.nil?

        @connection.call(
          :GET,
          '/things',
          type: nil,
          auth: [],
          query: [ObjectQuery::QueryParams.explode('filter', filter), ObjectQuery::QueryParams.explode('defaultFilter', default_filter), ObjectQuery::QueryParams.join('flatFilter', flat_filter), ObjectQuery::QueryParams.deep_object('deepFilter', deep_filter), { 'limit' => limit }.compact, ObjectQuery::QueryParams.delimited('tags', tags, ','), { 'explodedTags' => exploded_tags }.compact, { 'formTags' => form_tags }.compact, ObjectQuery::QueryParams.delimited('spaceTags', space_tags, ' '), ObjectQuery::QueryParams.delimited('pipeTags', pipe_tags, '|'), ObjectQuery::QueryParams.delimited('defaultPipeTags', default_pipe_tags, '|'), ObjectQuery::QueryParams.json('contentFilter', content_filter), ObjectQuery::QueryParams.json('contentTags', content_tags), ObjectQuery::QueryParams.json('contentColor', content_color), ObjectQuery::QueryParams.json('contentName', content_name), ObjectQuery::QueryParams.json('vendorFilter', vendor_filter), ObjectQuery::QueryParams.json('patchFilter', patch_filter)].reduce({}, :merge)
        )
      end
    end
  end
end
