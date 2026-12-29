"""Retain legacy TLS routes unchanged during additive batch3 migration."""
from pathlib import Path
import hashlib
import unittest

REPO = Path(__file__).resolve().parents[1]
LEGACY_HASHES = {'overview': 'ed556324f3f51c1c565217f3a7bf3c46c444d2be377e14ed7df5752c5c7a83c3', 'tls-certificate': '71f746093e2df0e61384d7d3c8092c7a3fb4c622184b3804a3e676bccd97f45a'}


class TLSMigrationTests(unittest.TestCase):
    def test_legacy_tls_sources_are_preserved(self):
        for name, expected in LEGACY_HASHES.items():
            path = REPO / "en_US/guides/network" / (name + ".md")
            content = path.read_bytes()
            for new, old in (
                (b"../../develop/tls/enable.md#enable-server-authentication", b"./emqx-mqtt-tls.md#enable-via-configuration-file"),
                (b"../../develop/tls/enable.md", b"./emqx-mqtt-tls.md"),
                (b"../../develop/tls/client-examples.md", b"./mqtt-client-tls.md"),
                (b"../../develop/tls/crl.md", b"./crl.md"),
                (b"../../develop/tls/ocsp.md", b"./ocsp.md"),
            ):
                content = content.replace(new, old)
            self.assertEqual(hashlib.sha256(content).hexdigest(), expected, name)


if __name__ == "__main__":
    unittest.main()
