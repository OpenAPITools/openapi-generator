import sys
from setuptools import setup, find_packages

NAME = "openapi_server"
VERSION = "1.0.0"

# To install the library, run the following
#
# python setup.py install
#
# prerequisite: setuptools
# http://pypi.python.org/pypi/setuptools

REQUIRES = [
    "connexion[flask,swagger-ui,uvicorn]>=3.3.0,<4.0.0",
    "swagger-ui-bundle>=1.1.0",
    "Flask>=2.2.0,<4.0.0",
    "python_dateutil>=2.6.0"
]

setup(
    name=NAME,
    version=VERSION,
    zip_safe=False,  # Connexion opens openapi.yaml from the filesystem.
    description="OpenAPI Petstore",
    author_email="",
    url="",
    keywords=["OpenAPI", "OpenAPI Petstore"],
    install_requires=REQUIRES,
    packages=find_packages(),
    package_data={'': ['openapi/openapi.yaml']},
    include_package_data=True,
    entry_points={
        'console_scripts': ['openapi_server=openapi_server.__main__:main']},
    long_description="""\
    This is a sample server Petstore server. For this sample, you can use the api key `special-key` to test the authorization filters.
    """
)

