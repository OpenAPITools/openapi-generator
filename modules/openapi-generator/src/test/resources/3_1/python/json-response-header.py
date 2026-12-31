from unittest import TestCase
from unittest.mock import Mock

from openapi_client.api.default_api import DefaultApi
from openapi_client.models.header_result import HeaderResult

check = TestCase()
api = DefaultApi()
data = b"\x00\xff"
raw = '{"path":"/file","size":2}'
api.api_client.call_api = Mock(return_value=Mock(
    status=200, data=data, headers={"x-JSON-result": raw, "X-Vendor-Json-Result": raw}
))
response = api.download_file_with_http_info()
metadata = api.parse_download_file_x_json_result_header(response)
check.assertIsInstance(metadata, HeaderResult)
check.assertEqual(metadata.path, "/file")
check.assertEqual(api.parse_download_file_x_vendor_json_result_header(response), metadata)
check.assertIsNone(api.parse_download_file_x_when_header(response))
check.assertEqual(response.raw_data, data)
check.assertEqual(response.data, data)
check.assertEqual(response.headers["x-JSON-result"], raw)
with check.assertRaises(ValueError):
    api.parse_get_header_metadata_x_json_result_header(response)
for headers in ({"X-Json-Result": "null"}, {"X-Json-Result": "{"},
                {"X-Json-Result": raw, "x-json-result": raw}):
    response.headers = headers
    with check.assertRaises(ValueError):
        api.parse_download_file_x_json_result_header(response)
