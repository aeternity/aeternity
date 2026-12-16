"""Run: python3 -m unittest discover -s test -p 'test_prepare_rocksdb.py'."""
import importlib.util
from pathlib import Path
import tempfile
import unittest

spec = importlib.util.spec_from_file_location(
    "prepare_rocksdb", Path(__file__).resolve().parents[1] / "scripts/prepare-rocksdb.py"
)
module = importlib.util.module_from_spec(spec)
spec.loader.exec_module(module)


class PrepareTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory()
        self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name)
        self.headers = []
        for name in module.HEADERS:
            p = self.root / "deps/rocksdb" / name
            p.parent.mkdir(parents=True, exist_ok=True)
            p.write_text('// license\n#pragma once\n#include <string>\nuint64_t value;\n')
            self.headers.append(p)

    def test_idempotence_and_preserves_existing_includes(self):
        self.headers[1].write_text('#pragma once\n#include <stdint.h>\n')
        self.assertEqual(len(module.prepare(self.root)), 2)
        self.assertEqual(module.prepare(self.root), [])
        self.assertIn('#include <cstdint>', self.headers[0].read_text())

    def test_missing_header_causes_no_partial_header_edits(self):
        self.headers[-1].unlink()
        with self.assertRaises(FileNotFoundError):
            module.prepare(self.root)
        self.assertNotIn('cstdint', self.headers[0].read_text())

    def test_stale_cache_updated_without_lowering_newer_policy(self):
        cache = self.root / '_build/cmake/CMakeCache.txt'
        cache.parent.mkdir(parents=True)
        cache.write_text('CMAKE_CXX_FLAGS:STRING=-O2\n')
        module.prepare(self.root)
        self.assertIn('CMAKE_CXX_FLAGS:STRING=-O2', cache.read_text())
        self.assertIn('CMAKE_POLICY_VERSION_MINIMUM:STRING=3.5', cache.read_text())
        self.assertEqual(module.prepare(self.root), [])
        cache.write_text('CMAKE_POLICY_VERSION_MINIMUM:STRING=3.20\n')
        module.prepare(self.root)
        self.assertIn('=3.20', cache.read_text())

    def test_bad_policy_rejected_before_writing(self):
        with self.assertRaises(ValueError):
            module.prepare(self.root, 'bad\nCACHE=1')
        self.assertNotIn('cstdint', self.headers[0].read_text())


if __name__ == '__main__':
    unittest.main()
