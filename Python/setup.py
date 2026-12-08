"""Build script for the Sereal Python port.

The C extension sereal._csereal is optional: when it cannot be built the
package still installs and SrlDecoder and SrlEncoder use pure Python.
Build it in place for the test suite with

    python3 setup.py build_ext --inplace

Snappy support is bundled. zlib and zstd use the same Python bindings as
pure Python, so the extension needs no codec libraries.
"""
import os

from setuptools import Extension, setup


def native_extension():
    snappy = os.path.join('shared', 'snappy')
    return Extension(
        'sereal._csereal',
        sources=[
            os.path.join('src', '_csereal.c'),
            os.path.join('src', 'srl_encoder.c'),
            os.path.join(snappy, 'csnappy_compress.c'),
            os.path.join(snappy, 'csnappy_decompress.c'),
        ],
        depends=[
            os.path.join('src', 'srl_siphash.h'),
            os.path.join('src', 'srl_encoder.h'),
            os.path.join(snappy, 'csnappy.h'),
            os.path.join(snappy, 'csnappy_compat.h'),
            os.path.join(snappy, 'csnappy_internal.h'),
            os.path.join(snappy, 'csnappy_internal_userspace.h'),
        ],
        include_dirs=['src', snappy],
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
