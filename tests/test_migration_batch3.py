"""Retain legacy TLS routes unchanged during additive batch3 migration."""
from pathlib import Path
import hashlib
import unittest

REPO = Path(__file__).resolve().parents[1]
LEGACY_HASHES = {'overview': 'ed556324f3f51c1c565217f3a7bf3c46c444d2be377e14ed7df5752c5c7a83c3', 'emqx-mqtt-tls': '13a8a77381950deb9d25deaca7268c4245224f6ecdc0c6650f035165394503d4', 'mqtt-client-tls': '339096fa2483bfd62e7711cc89566398684a8c8c04be83b54e9b3781034a8869', 'tls-certificate': '71f746093e2df0e61384d7d3c8092c7a3fb4c622184b3804a3e676bccd97f45a', 'crl': '32d6a60cd13880ffb280abba84167cf5bd2c5c38d499e1ecae829098dd63909f', 'ocsp': '238048d429132bc793fb61b252d7139b8380e8ac97e112d061cecabb3229fab4', 'psk-authentication': 'ab160d1c0b9bef62392516d690a1118b080379e7e0c8cb51c16529d641d35619'}


class TLSMigrationTests(unittest.TestCase):
    def test_legacy_tls_sources_are_preserved(self):
        for name, expected in LEGACY_HASHES.items():
            path = REPO / "en_US/guides/network" / (name + ".md")
            self.assertEqual(hashlib.sha256(path.read_bytes()).hexdigest(), expected, name)


if __name__ == "__main__":
    unittest.main()
