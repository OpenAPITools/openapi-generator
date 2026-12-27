#!/usr/bin/env python3

import connexion

from . import encoder
from .specification import add_api


def main():
    app = connexion.App(__name__, specification_dir='./openapi/')
    app.app.json_encoder = encoder.JSONEncoder
    add_api(app,
            arguments={'title': 'OpenAPI Petstore'},
            pythonic_params=True)

    app.run(port=8080)


if __name__ == '__main__':
    main()
