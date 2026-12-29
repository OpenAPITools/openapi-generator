import os
import unittest
from unittest.mock import AsyncMock, Mock, patch

import petstore_api


def get_field_from_formdata(formdata, name):
    return next(filter(lambda x: x[0]["name"] == name, formdata._fields))[-1]


class TestMultipleResponseTypes(unittest.IsolatedAsyncioTestCase):
    def setUpFiles(self):
        self.test_file_dir = os.path.join(os.path.dirname(__file__), "..", "testfiles")
        self.test_file_dir = os.path.realpath(self.test_file_dir)
        self.test_file_path = os.path.join(self.test_file_dir, "foo.png")

    def setUp(self):
        self.setUpFiles()

    async def test_multipart_requests(self):
        mock_resp = AsyncMock()
        mock_resp.return_value.aread.return_value = b"some text"
        mock_resp.return_value.status_code = 200
        mock_resp.return_value.headers = {}

        marker = petstore_api.TestObjectForMultipartRequestsRequestMarker(
            name="name",
        )

        with patch("httpx2.AsyncClient.request", mock_resp):
            async with petstore_api.ApiClient() as api_client:
                fake_api = petstore_api.FakeApi(api_client)
                await fake_api.test_object_for_multipart_requests(marker=marker)

        # success if no errors

    async def test_multipart_requests_with_file_and_additional_properties(self):
        mock_resp = Mock()
        mock_resp.status_code = 200
        mock_resp.aread = AsyncMock(
            return_value=b'{"code": 200, "type": "success", "message": "OK"}'
        )
        mock_resp.headers = {"Content-Type": "application/json"}

        mock_request = AsyncMock(return_value=mock_resp)
        with (
            open(self.test_file_path, "rb") as f,
            patch("httpx2.AsyncClient.request", mock_request),
        ):
            async with petstore_api.ApiClient() as api_client:
                fake_api = petstore_api.FakeApi(api_client)
                returned = await fake_api.upload_file_with_additional_properties(
                    file=(self.test_file_path, f.read()),
                    count=100,
                    object=petstore_api.UploadFileWithAdditionalPropertiesRequestObject(
                        name="foo"
                    ),
                )

        assert (
            returned.code == 200
            and returned.type == "success"
            and returned.message == "OK"
        )

        mock_request.assert_called_once()

        formdata = mock_request.call_args_list[0].kwargs["data"]

        data_object = formdata["object"]
        data_count = formdata["count"]

        assert type(data_count) is str
        assert type(data_object) is str


class TestRESTResponse(unittest.IsolatedAsyncioTestCase):
    async def test_read_caches_response_body(self):
        for body in (b"", b'{"message":"ok"}'):
            with self.subTest(body=body):
                raw = Mock(status_code=200, reason_phrase="OK",
                           headers={"Content-Type": "application/json"})
                raw.aread = AsyncMock(return_value=body)
                response = petstore_api.rest.RESTResponse(raw)
                self.assertIsNone(response.data)
                self.assertEqual(await response.read(), body)
                self.assertEqual(await response.read(), body)
                raw.aread.assert_awaited_once()
                self.assertEqual(response.status, 200)
                self.assertEqual(response.reason, "OK")
                self.assertEqual(response.headers, raw.headers)
