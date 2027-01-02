from unittest import TestCase
from unittest.mock import Mock

from urllib3 import HTTPHeaderDict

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

response.status_code = 200
response.headers = {"X-Byte": '"SGk="', "X-Bytes": '["SGk=", "QQ=="]'}
check.assertEqual(api.parse_download_file_x_byte_header(response), "SGk=")
check.assertEqual(api.parse_download_file_x_bytes_header(response), ["SGk=", "QQ=="])
response.headers = {"x-value": '"ok"'}
check.assertEqual(api.parse_read_x_value_200_header(response), "ok")
response.headers = {}
with check.assertRaises(ValueError):
    api.parse_read_x_value_200_header(response)
response.status_code = 201
response.headers = {"X-Value": "null"}
check.assertIsNone(api.parse_read_x_value_2xx_header(response))
response.headers = {"X-Value": "3"}
check.assertEqual(api.parse_read_x_value_2xx_header(response), 3)
for status in (200, 204):
    response.status_code = status
    with check.assertRaises(ValueError):
        api.parse_read_x_value_2xx_header(response)
response.headers = {"X-Value": "true"}
for status in (200, 201, 204):
    response.status_code = status
    with check.assertRaises(ValueError):
        api.parse_read_x_value_default_header(response)
response.status_code = 404
check.assertIs(api.parse_read_x_value_default_header(response), True)

# Exercise the transport mapping before Pydantic converts it to a dict.
headers = HTTPHeaderDict({"X-Json-Result": raw, "X-Vendor-Json-Result": raw})
headers.add("x-json-result", '{"path":"/other","size":3}')
api.api_client.call_api.return_value.headers = headers
response = api.download_file_with_http_info()
check.assertEqual(api.parse_download_file_x_vendor_json_result_header(response), metadata)
with check.assertRaises(ValueError):
    api.parse_download_file_x_json_result_header(response)
