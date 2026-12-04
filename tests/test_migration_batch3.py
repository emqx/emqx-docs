"""Retain legacy TLS routes unchanged during additive batch3 migration."""
from pathlib import Path
import hashlib
import unittest

REPO = Path(__file__).resolve().parents[1]
LEGACY_HASHES = {'overview': '5868430c862243e4c40b406a89171b3f15ef78fc04a413fbbfcb4dc2cc259d23', 'emqx-mqtt-tls': 'f154477df5d8c9cdd2766e428dab46662f8528722413500cbca07143e73bf792', 'mqtt-client-tls': '339096fa2483bfd62e7711cc89566398684a8c8c04be83b54e9b3781034a8869', 'tls-certificate': 'da330cbb235617fc5d2d59021db613b117834de94bfe8182a8a1445a89f1331d', 'crl': '32d6a60cd13880ffb280abba84167cf5bd2c5c38d499e1ecae829098dd63909f', 'ocsp': '238048d429132bc793fb61b252d7139b8380e8ac97e112d061cecabb3229fab4', 'psk-authentication': 'ab160d1c0b9bef62392516d690a1118b080379e7e0c8cb51c16529d641d35619'}


class TLSMigrationTests(unittest.TestCase):
    def test_legacy_tls_sources_are_preserved(self):
        for name, expected in LEGACY_HASHES.items():
            path = REPO / "en_US/guides/network" / (name + ".md")
            self.assertEqual(hashlib.sha256(path.read_bytes()).hexdigest(), expected, name)


if __name__ == "__main__":
    unittest.main()
