"""Exercise the moved Petstore package with the sample's installed Connexion version."""
import importlib
import shutil
import sys
from pathlib import Path
from tempfile import TemporaryDirectory
from unittest.mock import patch

import connexion
import yaml


def check(app, expected=b'do some magic!', **kwargs):
    # Use Connexion 3's ASGI client or Connexion 2's Flask client. The latter
    # does not have the ASGI middleware layer and exposes the client on app.app.
    factory = getattr(app, 'test_client', app.app.test_client)
    with factory() as client:
        response = client.get('/v2/store/inventory', headers={'api_key': 'special-key'})
        assert response.status_code == 200
        body = getattr(response, 'content', None)
        assert expected in (body if body is not None else response.data)
        assert client.get('/v2/store/inventory').status_code == 401


if __name__ == '__main__':
    with TemporaryDirectory() as tmp:
        # A different leaf name also rules out merely prefixing the old name.
        moved = Path(tmp, 'shop', 'services', 'catalog')
        shutil.copytree('openapi_server', moved)
        sys.path.insert(0, tmp)
        entry = importlib.import_module('shop.services.catalog.__main__')
        with patch.object(connexion.FlaskApp, 'run', check):
            entry.main()

        # An integrating application may replace a route or auth callback in
        # the bundled spec after generation. These references stay explicit,
        # even when the host uses the originally configured package prefix.
        host = Path(tmp, 'openapi_server', 'controllers')
        host.mkdir(parents=True)
        (host.parent / '__init__.py').touch()
        (host / '__init__.py').touch()
        (host / 'site_handlers.py').write_text(
            "def get_inventory(): return 'host inventory'\n")
        (host / 'site_auth.py').write_text(
            "def key(token, required_scopes=None): return {'uid': 'host'}\n")
        spec_path = moved / 'openapi' / 'openapi.yaml'
        spec = yaml.safe_load(spec_path.read_text())
        spec['paths']['/store/inventory']['get']['x-openapi-router-controller'] = (
            'openapi_server.controllers.site_handlers')
        spec['components']['securitySchemes']['api_key']['x-apikeyInfoFunc'] = (
            'openapi_server.controllers.site_auth.key')
        spec_path.write_text(yaml.safe_dump(spec))

        def check_external(app, **kwargs):
            check(app, expected=b'host inventory')

        with patch.object(connexion.FlaskApp, 'run', check_external):
            entry.main()
