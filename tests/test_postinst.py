import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

ROOT = Path(__file__).resolve().parents[1]

class HookTest(unittest.TestCase):
    def setUp(self):
        self.tmp = tempfile.TemporaryDirectory(prefix='ae-postinst-')
        self.addCleanup(self.tmp.cleanup)
        self.root = Path(self.tmp.name)
        self.release = self.root/'opt/aeternity'
        shutil.copytree(ROOT/'priv/pkg/postinst.d', self.release/'postinst.d')
        for name, data in [('data/aecore/.genesis/accounts.json', '{}'),
                           ('data/aecore/.pre_iris_map_ordering.json', '{"fixture":"ordering"}'),
                           ('lib/emcl-0.1.0/priv/emcl_nif.so', 'fixture'),
                           ('bin/aeternity', '#!/bin/sh\nexit 0\n')]:
            p = self.release/name; p.parent.mkdir(parents=True, exist_ok=True)
            p.write_text(data); p.chmod(0o755)
        fake = self.root/'fake';fake.mkdir()
        scripts = {
            'id': '#!/bin/sh\nif [ "$#" -eq 1 ]; then echo 0; else echo 12345; fi\n',
            'getent': '#!/bin/sh\nexit 0\n',
            'chown': '#!/bin/sh\nexit 0\n',
            'systemctl': '#!/bin/sh\nexit 0\n',
            'runuser': '#!/bin/sh\nshift 4; [ "$1" = -- ]; shift; exec "$@"\n',
            'install': '''#!/usr/bin/env python3
import subprocess, sys
args=[]; it=iter(sys.argv[1:])
for a in it:
    if a in ('-o','-g'): next(it)
    else: args.append(a)
subprocess.run(['/usr/bin/install']+args, check=True)
''',
        }
        for name, data in scripts.items():
            p=fake/name;p.write_text(data);p.chmod(0o755)
        self.env = dict(os.environ, PATH=str(fake)+':'+os.environ['PATH'],
            INSTALL_DIR=str(self.release), ETC_DIR=str(self.root/'etc/aeternity'),
            VAR_DIR=str(self.root/'var/lib/aeternity'), LOG_DIR=str(self.root/'var/log/aeternity'),
            UNIT_CONFIG_DIR=str(self.root/'etc/systemd/system'),
            PKG_USER='aeternity',PKG_GROUP='aeternity',CREATE_USER='true',AUTO_START='false')
        self.config=Path(self.env['ETC_DIR'])/'aeternity.yaml'
        self.state=Path(self.env['VAR_DIR'])

    def run_hook(self):
        return subprocess.run(['sh',str(self.release/'postinst.d/20-setup-aeternity.sh'),'configure'],
                              env=self.env,capture_output=True,text=True)

    def test_install_then_upgrade_preserves_config_and_state(self):
        first=self.run_hook();self.assertEqual(first.returncode,0,first.stderr)
        original=self.config.read_bytes()
        marker=self.state/'data/mnesia/existing-db';marker.write_text('do not modify')
        second=self.run_hook();self.assertEqual(second.returncode,0,second.stderr)
        self.assertEqual(original,self.config.read_bytes())
        self.assertEqual(marker.read_text(),'do not modify')
        self.assertTrue((self.state/'data/aecore/.genesis').is_symlink())
        self.assertIn('peer_password:', original.decode())

    def test_missing_nif_fails_before_state_creation(self):
        (self.release/'lib/emcl-0.1.0/priv/emcl_nif.so').unlink()
        result=self.run_hook();self.assertNotEqual(result.returncode,0)
        self.assertIn('missing emcl_nif.so',result.stderr)
        self.assertFalse(self.state.exists())

    def test_replay_file_on_install_and_upgrade(self):
        src = self.release/'data/aecore/.pre_iris_map_ordering.json'
        dst = self.state/'data/aecore'/src.name
        first = self.run_hook()
        self.assertEqual(first.returncode, 0, first.stderr)
        self.assertEqual(dst.resolve(), src)
        dst.unlink()  # The previous Arch package left this path absent.
        hook = self.release/'postinst.d/assets/ensure-pre-iris-map-ordering.sh'
        def upgrade():
            return subprocess.run(['sh', str(hook), '7.3.0-2', '7.3.0-1'],
                                  env=self.env, capture_output=True, text=True)
        for _ in range(2):
            result = upgrade()
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertEqual(dst.resolve(), src)
        dst.unlink()
        dst.write_bytes(src.read_bytes())
        self.assertEqual(upgrade().returncode, 0)
        self.assertFalse(dst.is_symlink())
        dst.write_text('local content')
        self.assertNotEqual(upgrade().returncode, 0)
        self.assertEqual(dst.read_text(), 'local content')
        dst.unlink()
        dst.symlink_to('missing-target')
        self.assertNotEqual(upgrade().returncode, 0)
        self.assertEqual(os.readlink(dst), 'missing-target')
        dst.unlink()
        src.unlink()
        self.assertNotEqual(upgrade().returncode, 0)
        self.assertFalse(dst.is_symlink())

    def test_existing_db_without_config_does_not_get_new_credentials(self):
        db=self.state/'data/mnesia';db.mkdir(parents=True)
        (db/'existing').write_text('database')
        result=self.run_hook();self.assertNotEqual(result.returncode,0)
        self.assertIn('existing state or alternate configuration',result.stderr)
        self.assertFalse(self.config.exists())

    def test_conflicting_asset_link_is_preserved(self):
        assets=self.state/'data/aecore';assets.mkdir(parents=True)
        (assets/'.genesis').symlink_to('/some/other/genesis')
        result=self.run_hook();self.assertNotEqual(result.returncode,0)
        self.assertEqual(os.readlink(assets/'.genesis'),'/some/other/genesis')

if __name__=='__main__':unittest.main()
