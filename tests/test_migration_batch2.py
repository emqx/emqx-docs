"""Keep legacy access-control sources unchanged during additive migration."""
from pathlib import Path
import hashlib
import unittest


REPO = Path(__file__).resolve().parents[1]
LEGACY_HASHES = {'authn/authn': '7066ac807404c9fe9731c6eff6cddb86fa90f28647e80b26fc21cf72f0c09682', 'authn/mnesia': '645b0dc5b276495b554726662ee941f047c2d6f6a02f7f073b19f5fd42c6e713', 'authn/user_management': '0f5daf9d9b9e574360914a6b2f4be0184a16031d7385dc9c81d916c5fda8b9da', 'authz/authz': '7cea06820ffcad6a89e1fb3f13517b672e3bc5cf48327e83cb1f6cdc0f5b6592', 'authz/mnesia': '53d9420ee7bf1754aff0b91af5270f7fa932567852ec283d2e1515cd99167746'}


class AccessControlMigrationTests(unittest.TestCase):
    def test_legacy_access_control_pages_are_preserved(self):
        for name, expected in LEGACY_HASHES.items():
            path = REPO / "en_US/guides/access-control" / (name + ".md")
            self.assertEqual(hashlib.sha256(path.read_bytes()).hexdigest(), expected, name)



if __name__ == "__main__":
    unittest.main()
