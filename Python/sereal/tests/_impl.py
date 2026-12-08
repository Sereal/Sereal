"""Run test cases against both the C and the pure Python implementations."""
import sys
from unittest import mock

from sereal import decoder as decoder_mod
from sereal import encoder as encoder_mod


class _Native:
    def setUp(self):
        if decoder_mod._csereal is None or encoder_mod._csereal is None:
            self.skipTest('the C extension sereal._csereal is not available')
        super().setUp()


class _PurePython:
    def setUp(self):
        for module in (decoder_mod, encoder_mod):
            patcher = mock.patch.object(module, '_csereal', None)
            patcher.start()
            self.addCleanup(patcher.stop)
        super().setUp()


def both_implementations(cls):
    """Run cls against the C extension and add a PurePython twin of it.

    The decorated name runs with the C extension and skips when it is not
    built; the twin, named with a PurePython suffix, hides the extension so
    every SrlDecoder and SrlEncoder it constructs uses pure Python.
    """
    module = sys.modules[cls.__module__]
    for mixin, suffix in ((_PurePython, 'PurePython'), (_Native, '')):
        name = cls.__name__ + suffix
        variant = type(name, (mixin, cls), {'__module__': cls.__module__, '__qualname__': name})
        setattr(module, name, variant)
    return getattr(module, cls.__name__)
