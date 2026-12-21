import unittest
from collections import Counter

from coverage import index, possessions, resolve


class CoverageTests(unittest.TestCase):
    def test_duplicate_source_keys(self):
        with self.assertRaises(ValueError):
            index([{"game":1},{"game":1}],["game"])

    def test_conflicting_team_ids(self):
        for counts in (Counter(a=2), Counter(a=3,b=2), Counter()):
            with self.assertRaises(ValueError):
                resolve({"T":counts})
        with self.assertRaises(ValueError):
            resolve({"T":Counter(a=5),"U":Counter(a=6)})

    def test_clear_consensus(self):
        self.assertEqual(resolve({"T":Counter(a=8,b=1),"U":Counter(c=4)}),{"T":"a","U":"c"})

    def test_possessions_and_corruption(self):
        stats = dict(FGM=30,FGA=60,FGM3=5,FGA3=10,FTM=8,FTA=10,TO=9,OR=8,Score=73)
        row = {s+k:v for s in "WL" for k,v in stats.items()}
        row["WTO"] = 11
        self.assertAlmostEqual(possessions(row),66.75)
        with self.assertRaises(ValueError):
            possessions(dict(row,WScore=72))
        with self.assertRaises(ValueError):
            possessions(dict(row,LFTA=7))


if __name__ == "__main__":
    unittest.main()
