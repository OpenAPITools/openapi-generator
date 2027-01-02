from pathlib import Path

from connexion.spec import Specification


def add_api(app, **options):
    """Register the bundled specification from this package's installed location."""
    original = 'openapi_server'
    if __package__ == original:
        return app.add_api('openapi.yaml', **options)

    path = Path(__file__).parent / 'openapi' / 'openapi.yaml'
    spec = Specification.load(path, arguments=options.get('arguments')).raw

    def relocate(mapping, key, expected):
        if mapping.get(key) == expected:
            mapping[key] = __package__ + expected[len(original):]

    # Only references supplied by the generator are relocatable. Explicit
    # references and any subsequent edits to the specification keep their values.
    paths = spec.get('paths', {})
    for path_name, method, expected in (
        ("/pet", "put", "openapi_server.controllers.pet_controller"),
        ("/pet", "post", "openapi_server.controllers.pet_controller"),
        ("/pet/findByStatus", "get", "openapi_server.controllers.pet_controller"),
        ("/pet/findByTags", "get", "openapi_server.controllers.pet_controller"),
        ("/pet/{petId}", "get", "openapi_server.controllers.pet_controller"),
        ("/pet/{petId}", "post", "openapi_server.controllers.pet_controller"),
        ("/pet/{petId}", "delete", "openapi_server.controllers.pet_controller"),
        ("/pet/{petId}/uploadImage", "post", "openapi_server.controllers.pet_controller"),
        ("/store/inventory", "get", "openapi_server.controllers.store_controller"),
        ("/store/order", "post", "openapi_server.controllers.store_controller"),
        ("/store/order/{orderId}", "get", "openapi_server.controllers.store_controller"),
        ("/store/order/{orderId}", "delete", "openapi_server.controllers.store_controller"),
        ("/user", "post", "openapi_server.controllers.user_controller"),
        ("/user/createWithArray", "post", "openapi_server.controllers.user_controller"),
        ("/user/createWithList", "post", "openapi_server.controllers.user_controller"),
        ("/user/login", "get", "openapi_server.controllers.user_controller"),
        ("/user/logout", "get", "openapi_server.controllers.user_controller"),
        ("/user/{username}", "get", "openapi_server.controllers.user_controller"),
        ("/user/{username}", "put", "openapi_server.controllers.user_controller"),
        ("/user/{username}", "delete", "openapi_server.controllers.user_controller"),
        ("/fake/query_param_default", "get", "openapi_server.controllers.fake_controller"),
    ):
        relocate(paths.get(path_name, {}).get(method, {}), 'x-openapi-router-controller', expected)

    schemes = spec.get('components', {}).get('securitySchemes', {})
    for name, key, expected in (
        ("petstore_auth", "x-tokenInfoFunc", "openapi_server.controllers.security_controller.info_from_petstore_auth"),
        ("petstore_auth", "x-scopeValidateFunc", "openapi_server.controllers.security_controller.validate_scope_petstore_auth"),
        ("api_key", "x-apikeyInfoFunc", "openapi_server.controllers.security_controller.info_from_api_key"),
    ):
        relocate(schemes.get(name, {}), key, expected)

    return app.add_api(spec, **options)
