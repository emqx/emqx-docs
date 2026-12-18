"""Keep legacy access-control sources unchanged during additive migration."""
from pathlib import Path
import hashlib
import unittest


REPO = Path(__file__).resolve().parents[1]
LEGACY_HASHES = {'authn/authn': 'be3dcaa560ba8d5d77a0e2098b36623415f2921967c41042a2b9a7d30f75cbde', 'authn/mnesia': '645b0dc5b276495b554726662ee941f047c2d6f6a02f7f073b19f5fd42c6e713', 'authn/user_management': '0f5daf9d9b9e574360914a6b2f4be0184a16031d7385dc9c81d916c5fda8b9da', 'authz/authz': '7cea06820ffcad6a89e1fb3f13517b672e3bc5cf48327e83cb1f6cdc0f5b6592', 'authz/mnesia': '53d9420ee7bf1754aff0b91af5270f7fa932567852ec283d2e1515cd99167746'}


class AccessControlMigrationTests(unittest.TestCase):
    def test_legacy_access_control_pages_are_preserved(self):
        for name, expected in LEGACY_HASHES.items():
            path = REPO / "en_US/guides/access-control" / (name + ".md")
            content = path.read_bytes()
            if name == "authn/authn":
                content = content.replace(b"../../../develop/tls/psk.md", b"../../network/psk-authentication.md")
            self.assertEqual(hashlib.sha256(content).hexdigest(), expected, name)



if __name__ == "__main__":
    unittest.main()
