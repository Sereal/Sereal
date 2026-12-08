"""Build script for the Sereal Python port.

The C extension sereal._csereal is optional: when it cannot be built the
package still installs and SrlDecoder uses the pure Python decoder.
Build it in place for the test suite with

    python3 setup.py build_ext --inplace

Snappy and zlib support are bundled. zstd support links the system
libzstd when its header and library are found; set SEREAL_WITH_ZSTD=0 to
build without it, in which case zstd documents go to the pure Python
decoder and whichever zstd binding it finds.
"""
import os

from setuptools import Extension, setup
from setuptools.command.build_ext import build_ext


class BuildExt(build_ext):
    def build_extensions(self):
        for ext in self.extensions:
            if ext.name == 'sereal._csereal' and self._want_zstd():
                ext.define_macros.append(('SRL_HAVE_ZSTD', '1'))
                ext.libraries.append('zstd')
        super().build_extensions()

    def _want_zstd(self):
        if os.environ.get('SEREAL_WITH_ZSTD', '') == '0':
            return False
        probe_dir = os.path.join(self.build_temp, 'zstd-probe')
        os.makedirs(probe_dir, exist_ok=True)
        source = os.path.join(probe_dir, 'probe.c')
        with open(source, 'w') as fh:
            fh.write('#include <zstd.h>\n'
                     'int main(void) { return (int)ZSTD_versionNumber() == 0; }\n')
        try:
            objects = self.compiler.compile([source], output_dir=probe_dir)
            self.compiler.link_executable(objects, 'probe', output_dir=probe_dir,
                                          libraries=['zstd'])
        except Exception:
            print('sereal: libzstd not found; zstd documents use the pure Python decoder')
            return False
        return True


def native_extension():
    snappy = os.path.join('shared', 'snappy')
    miniz = os.path.join('shared', 'miniz')
    return Extension(
        'sereal._csereal',
        sources=[
            os.path.join('src', '_csereal.c'),
            os.path.join(snappy, 'csnappy_decompress.c'),
            os.path.join(miniz, 'miniz.c'),
        ],
        depends=[
            os.path.join(snappy, 'csnappy.h'),
            os.path.join(snappy, 'csnappy_compat.h'),
            os.path.join(snappy, 'csnappy_internal.h'),
            os.path.join(snappy, 'csnappy_internal_userspace.h'),
            os.path.join(miniz, 'miniz.h'),
        ],
        include_dirs=['src', snappy, miniz],
        # only the inflate API of miniz is needed
        define_macros=[
            ('MINIZ_NO_STDIO', '1'),
            ('MINIZ_NO_ARCHIVE_APIS', '1'),
            ('MINIZ_NO_TIME', '1'),
            ('MINIZ_NO_ZLIB_COMPATIBLE_NAMES', '1'),
        ],
        optional=True,
    )


setup(
    name='sereal',
    version='7.0.0',
    description='Read and write Sereal documents',
    packages=['sereal'],
    ext_modules=[native_extension()],
    cmdclass={'build_ext': BuildExt},
    python_requires='>=3.8',
)
