"""Build script for the Sereal Python port.

The C extension sereal._csereal is optional: when it cannot be built the
package still installs and SrlDecoder uses the pure Python decoder.
Build it in place for the test suite with

    python3 setup.py build_ext --inplace
"""
import os

from setuptools import Extension, setup

HERE = os.path.dirname(os.path.abspath(__file__))


def native_extension():
    sources = ['src/_csereal.c']
    return Extension(
        'sereal._csereal',
        sources=sources,
        depends=[],
        include_dirs=['src'],
        optional=True,
    )


setup(
    name='sereal',
    version='7.0.0',
    description='Read and write Sereal documents',
    packages=['sereal'],
    ext_modules=[native_extension()],
    python_requires='>=3.8',
)
