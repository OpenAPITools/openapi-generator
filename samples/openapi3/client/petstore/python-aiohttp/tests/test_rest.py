import asyncio
import os
import socket
import ssl
import unittest
from unittest.mock import AsyncMock, Mock, patch

import aiohttp
from aiohttp import web
from aiohttp import test_utils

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
        mock_resp.return_value.read.return_value = b"some text"
        mock_resp.return_value.status = 200
        mock_resp.return_value.headers = {}

        marker = petstore_api.TestObjectForMultipartRequestsRequestMarker(
            name="name",
        )

        with patch("aiohttp.ClientSession.request", mock_resp):
            async with petstore_api.ApiClient() as api_client:
                fake_api = petstore_api.FakeApi(api_client)
                await fake_api.test_object_for_multipart_requests(marker=marker)

        # success if no errors

    async def test_multipart_requests_with_file_and_additional_properties(self):
        mock_resp = Mock()
        mock_resp.status = 200
        mock_resp.read = AsyncMock(
            return_value=b'{"code": 200, "type": "success", "message": "OK"}'
        )
        mock_resp.headers = {"Content-Type": "application/json"}

        mock_request = AsyncMock(return_value=mock_resp)
        with open(self.test_file_path, "rb") as f, patch(
            "aiohttp.ClientSession.request", mock_request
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

        data_object = get_field_from_formdata(formdata, "object")
        data_count = get_field_from_formdata(formdata, "count")

        assert type(data_count) is str
        assert type(data_object) is str


class TestAssertHostname(unittest.TestCase):
    def test_assert_hostname_false_disables_hostname_check(self):
        config = petstore_api.Configuration()
        config.assert_hostname = False

        client = petstore_api.rest.RESTClientObject(config)

        self.assertFalse(client.ssl_context.check_hostname)
        self.assertEqual(ssl.CERT_REQUIRED, client.ssl_context.verify_mode)

    def test_assert_hostname_does_not_reenable_verification(self):
        config = petstore_api.Configuration()
        config.verify_ssl = False
        config.assert_hostname = True

        client = petstore_api.rest.RESTClientObject(config)

        self.assertFalse(client.ssl_context.check_hostname)
        self.assertEqual(ssl.CERT_NONE, client.ssl_context.verify_mode)


class TestRequestTimeout(unittest.IsolatedAsyncioTestCase):
    async def test_request_timeout_is_passed_to_aiohttp(self):
        cases = [
            ((5, 10), aiohttp.ClientTimeout(connect=5, sock_read=10)),
            (5, 5),
            (aiohttp.ClientTimeout(total=5), aiohttp.ClientTimeout(total=5)),
        ]
        for request_timeout, expected in cases:
            with self.subTest(request_timeout=request_timeout):
                mock_request = AsyncMock()
                client = petstore_api.rest.RESTClientObject(petstore_api.Configuration())
                with patch("aiohttp.ClientSession.request", mock_request):
                    await client.request(
                        "GET", "http://localhost/v2/store/inventory",
                        _request_timeout=request_timeout,
                    )
                await client.close()

                self.assertEqual(expected, mock_request.call_args.kwargs["timeout"])

    async def test_connect_read_pair_limits_response_read(self):
        async def slow_handler(request: web.Request) -> web.Response:
            await asyncio.sleep(1)
            return web.json_response({})

        app = web.Application()
        app.router.add_get("/v2/store/inventory", slow_handler)
        async with test_utils.TestServer(app) as server:
            config = petstore_api.Configuration(host=str(server.make_url("/v2")))
            async with petstore_api.ApiClient(config) as api_client:
                api = petstore_api.StoreApi(api_client)
                with self.assertRaises(aiohttp.SocketTimeoutError):
                    await api.get_inventory(_request_timeout=(60.0, 0.1))


class TestSocketOptions(unittest.IsolatedAsyncioTestCase):
    async def get_keepalive(self, socket_options):
        finish = asyncio.Event()

        async def handler(request: web.Request) -> web.StreamResponse:
            # keep the response open so that the client holds its connection
            response = web.StreamResponse()
            await response.prepare(request)
            await finish.wait()
            return response

        app = web.Application()
        app.router.add_get("/", handler)
        async with test_utils.TestServer(app) as server:
            config = petstore_api.Configuration(socket_options=socket_options)
            client = petstore_api.rest.RESTClientObject(config)
            try:
                response = await client.request("GET", str(server.make_url("/")))
                transport = response.response.connection.transport
                sock = transport.get_extra_info("socket")
                keepalive = sock.getsockopt(socket.SOL_SOCKET, socket.SO_KEEPALIVE)
                finish.set()
                await response.read()
                return keepalive
            finally:
                finish.set()
                await client.close()

    async def test_socket_options_are_applied(self):
        keepalive = (socket.SOL_SOCKET, socket.SO_KEEPALIVE, 1)

        self.assertEqual(0, await self.get_keepalive(None))
        self.assertNotEqual(0, await self.get_keepalive([keepalive]))


class TestRESTResponse(unittest.IsolatedAsyncioTestCase):
    async def test_read_caches_response_body(self):
        for body in (b"", b'{"message":"ok"}'):
            with self.subTest(body=body):
                raw = Mock(status=200, reason="OK",
                           headers={"Content-Type": "application/json"})
                raw.read = AsyncMock(return_value=body)
                response = petstore_api.rest.RESTResponse(raw)
                self.assertIsNone(response.data)
                self.assertEqual(await response.read(), body)
                self.assertEqual(await response.read(), body)
                raw.read.assert_awaited_once()
                self.assertEqual(response.status, 200)
                self.assertEqual(response.reason, "OK")
                self.assertEqual(response.headers, raw.headers)
