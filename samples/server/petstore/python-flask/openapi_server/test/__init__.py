import logging

import connexion
from flask_testing import TestCase

from ..encoder import JSONEncoder
from ..specification import add_api


class BaseTestCase(TestCase):

    def create_app(self):
        logging.getLogger('connexion.operation').setLevel('ERROR')
        app = connexion.App(__name__, specification_dir='../openapi/')
        app.app.json_encoder = JSONEncoder
        add_api(app, pythonic_params=True)
        return app.app
