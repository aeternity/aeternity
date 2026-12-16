"""Exercise fetch -> patch -> build ordering without fetching or compiling."""
from pathlib import Path
import os
import shutil
import subprocess
import tempfile
import unittest


class WrapperTest(unittest.TestCase):
    def test_profile_and_preparation_reach_package_command(self):
        source = Path(__file__).resolve().parents[1]
        with tempfile.TemporaryDirectory(prefix="aeternity test ") as tmp:
            root = Path(tmp)
            shutil.copytree(source / "scripts", root / "scripts")
            (root / 'priv/pkg').mkdir(parents=True)
            shutil.copy2(source / 'priv/pkg/arch-pkgrel', root / 'priv/pkg/arch-pkgrel')
            fake = root / "rebar3"
            fake.write_text('''#!/usr/bin/env python3
import os, sys
from pathlib import Path
assert sys.argv[1:3] == ['as', 'prod'], sys.argv
assert os.environ['CMAKE_POLICY_VERSION_MINIMUM'] == '3.5'
base = Path('_build/prod/lib/rocksdb/deps/rocksdb')
names = ['db/blob/blob_file_meta.h', 'include/rocksdb/trace_record.h',
         'include/rocksdb/trace_record_result.h']
if sys.argv[3] == 'get-deps':
    assert os.environ['FPMOPTS'] == '--verbose'
    for name in names:
        p = base / name
        p.parent.mkdir(parents=True, exist_ok=True)
        p.write_text('#pragma once\\n#include <string>\\n')
else:
    import shlex
    assert shlex.split(os.environ['FPMOPTS']) == [
        '--verbose', '--iteration', Path('priv/pkg/arch-pkgrel').read_text().strip(),
        '--after-upgrade', 'priv/pkg/postinst.d/assets/ensure-pre-iris-map-ordering.sh']
    assert sys.argv[3:] == ['pkg', 'gen', '--target', 'arch', '--fpm', '--version', '1.2.3']
    assert all('#include <cstdint>' in (base / n).read_text() for n in names)
    Path('build-verified').touch()
''')
            fake.chmod(0o755)
            fpm = root / "fpm"
            fpm.write_text('#!/bin/sh\nexit 0\n')
            fpm.chmod(0o755)
            env = dict(os.environ, PATH=str(root) + os.pathsep + os.environ['PATH'])
            env.pop('CMAKE_POLICY_VERSION_MINIMUM', None)
            env.pop('AETERNITY_BUILD_PROFILE', None)
            env['REBAR3'] = str(fake)
            env['FPMOPTS'] = '--verbose'
            subprocess.run(['bash', str(root / 'scripts/build-arch.sh'), 'package',
                            '--version', '1.2.3'], env=env, check=True,
                           capture_output=True, text=True)
            self.assertTrue((root / 'build-verified').exists())


if __name__ == '__main__':
    unittest.main()
