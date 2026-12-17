"""Offline pin checks. Pass the ACVP gen-val/json-files directory to verify provenance."""
import hashlib
import json
from pathlib import Path
import sys
import unittest


FIXTURE = Path(__file__).parent / "fixtures/pq/vectors.json"
# (group, case); the signature cases use the pure external interface.
CASES = {
    "ML-DSA-keyGen": [(2, 26)],
    "ML-DSA-sigGen": [(3, 32)],
    "ML-DSA-sigVer": [(3, 32), (3, 33)],
    "ML-KEM-keyGen": [(2, 26)],
    "ML-KEM-encapDecap": [(2, 26), (5, 86), (5, 87), (9, 126), (9, 127), (10, 136), (10, 139)],
}


def extract(root):
    """Project individual public test values, never whole ACVP groups."""
    result = {}
    for mode, ids in CASES.items():
        path = root / (mode + "-FIPS204" if mode.startswith("ML-DSA") else mode + "-FIPS203")
        cases = {}
        for part in ("prompt", "expectedResults"):
            raw = (path / (part + ".json")).read_bytes()
            cases[part + "Sha256"] = hashlib.sha256(raw).hexdigest()
            groups = json.loads(raw)["testGroups"]
            for group, case in ids:
                g, = (item for item in groups if item["tgId"] == group)
                t, = (item for item in g["tests"] if item["tcId"] == case)
                row = cases.setdefault(f"{group}/{case}", {})
                if part == "prompt":
                    for key in ("parameterSet", "function", "signatureInterface", "preHash", "deterministic"):
                        if key in g:
                            row[key] = g[key]
                row[part] = {k: v for k, v in t.items() if k != "tcId"}
        result[mode] = cases
    return result



class VectorTests(unittest.TestCase):
    def test_pinned_inputs_and_answers(self):
        data = FIXTURE.read_text(encoding="utf-8").encode()
        self.assertEqual(hashlib.sha256(data).hexdigest(),
                         "0feebb7df8b9ede73c1f342835d7671679b8a0db6a796163f2a79542a8b39234")
        vectors = json.loads(data)
        self.assertEqual(vectors.keys(), CASES.keys())
        for mode, ids in CASES.items():
            parameter = "ML-DSA-65" if mode.startswith("ML-DSA") else "ML-KEM-768"
            rows = vectors[mode]
            self.assertEqual({k for k in rows if "/" in k}, {f"{g}/{t}" for g, t in ids})
            for group, case in ids:
                self.assertEqual(rows[f"{group}/{case}"]["parameterSet"], parameter)

    def test_expected_rejections(self):
        vectors = json.loads(FIXTURE.read_bytes())
        kem = vectors["ML-KEM-encapDecap"]
        signatures = vectors["ML-DSA-sigVer"]
        for rows, good, bad in [(signatures, "3/32", "3/33"), (kem, "9/127", "9/126"),
                                (kem, "10/139", "10/136")]:
            self.assertIs(rows[good]["expectedResults"]["testPassed"], True)
            self.assertIs(rows[bad]["expectedResults"]["testPassed"], False)

        # FIPS 203, Algorithm 18: implicit rejection returns J(z || c), not an error.
        for case in ("5/86", "5/87"):
            row = kem[case]
            dk = bytes.fromhex(row["prompt"]["dk"])
            c = bytes.fromhex(row["prompt"]["c"])
            key = bytes.fromhex(row["expectedResults"]["k"])
            self.assertEqual((len(dk), len(c), len(key)), (2400, 1088, 32))
            fallback = hashlib.shake_256(dk[-32:] + c).digest(32)
            self.assertEqual(key == fallback, case == "5/87")


if __name__ == "__main__":
    if len(sys.argv) == 3 and sys.argv[1] == "--source":
        if extract(Path(sys.argv[2])) != json.loads(FIXTURE.read_bytes()):
            sys.exit("ACVP source hashes or selected values differ")
        del sys.argv[1:]
    unittest.main()
