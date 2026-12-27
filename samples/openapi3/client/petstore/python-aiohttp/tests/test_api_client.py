# coding: utf-8

# flake8: noqa

import unittest
import weakref
from unittest.mock import patch

import petstore_api

HOST = 'http://localhost/v2'

class TestApiClient(unittest.IsolatedAsyncioTestCase):
    async def test_request_timeout(self):
        config = petstore_api.Configuration()
        self.assertIsNone(config.request_timeout)
        async with petstore_api.ApiClient(config) as client:
            api = petstore_api.StoreApi(client)
            with patch.object(client.rest_client, 'request') as request:
                for timeout in (None, 2.0, (1.0, 3.0)):
                    with self.subTest(timeout=timeout):
                        config.request_timeout = timeout
                        await api.get_inventory_without_preload_content()
                        self.assertEqual(request.call_args.kwargs['_request_timeout'], timeout)

                await api.get_inventory_without_preload_content(_request_timeout=4.0)
                self.assertEqual(request.call_args.kwargs['_request_timeout'], 4.0)

                # Generated API methods validate timeouts as strictly positive.
                await client.call_api('GET', HOST, _request_timeout=0)
                self.assertEqual(request.call_args.kwargs['_request_timeout'], 0)

    async def test_request_timeout_from_default_configuration(self):
        config = petstore_api.Configuration(request_timeout=(1.0, 3.0))
        with patch.object(petstore_api.Configuration, '_default', None):
            petstore_api.Configuration.set_default(config)
            async with petstore_api.ApiClient() as client:
                with patch.object(client.rest_client, 'request') as request:
                    await petstore_api.StoreApi(client).get_inventory_without_preload_content()
                    self.assertEqual(request.call_args.kwargs['_request_timeout'], (1.0, 3.0))

    async def test_ignore_operation_servers(self):
        config = petstore_api.Configuration(host=HOST)
        async with petstore_api.ApiClient(config) as client:
            user_api_instance = petstore_api.UserApi(client)

            config_ignore = petstore_api.Configuration(host=HOST, ignore_operation_servers=True)
            client_ignore = petstore_api.ApiClient(config_ignore)
            user_api_instance_ignore = petstore_api.UserApi(client_ignore)

            params_to_serialize = {
                'user': petstore_api.User(id=1, username='test'),
                '_request_auth': None,
                '_content_type': 'application/json',
                '_headers': None,
                '_host_index': 0
            }

            # operation servers should be used
            _, url, *_ = user_api_instance._create_user_serialize(**params_to_serialize)
            self.assertEqual(client.configuration.host, HOST)
            self.assertEqual(url, 'http://localhost/v2/user')

            # operation servers should be ignored
            _, url_ignore, *_ = user_api_instance_ignore._create_user_serialize(**params_to_serialize)
            self.assertEqual(client.configuration.host, HOST)
            self.assertEqual(url_ignore, HOST + '/user')
