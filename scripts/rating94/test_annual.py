import csv
import tempfile
import unittest
from datetime import date
from pathlib import Path
from annual_check import check


class ReleaseTest(unittest.TestCase):
    def test_release_boundaries(self):
        with tempfile.TemporaryDirectory() as folder:
            root = Path(folder)
            def write(name,rows):
                with (root/(name+".csv")).open("w",newline="") as f:
                    w = csv.DictWriter(f,fieldnames=rows[0])
                    w.writeheader()
                    w.writerows(rows)
            write("MSeasons",[dict(Season=2026,DayZero="11/03/2025")])
            teams = [dict(Season=2026,TeamID=t) for t in (1,2)]
            write("MTeams",teams)
            write("MTeamConferences",teams)
            write("MNCAATourneySeeds",[dict(t,Seed=i) for i,t in enumerate(teams)])
            game = dict(Season=2026,DayNum=132,WTeamID=1,LTeamID=2,WScore=74,LScore=73,
                        WLoc="H",NumOT=0)
            write("MRegularSeasonCompactResults",[game])
            box = dict(game)
            for s in "WL":
                for k,v in dict(FGM=30,FGA=60,FGM3=5,FGA3=12,FTM=9 if s=="W" else 8,
                                FTA=10,TO=10,OR=9).items():
                    box[s+k]=v
            write("MRegularSeasonDetailedResults",[box])
            self.assertEqual(check(root,2026,date(2026,3,15),2)["games"],1)
            for day,n in [(16,2),(14,2),(15,3)]:
                with self.assertRaises(ValueError):
                    check(root,2026,date(2026,3,day),n)
            write("MRegularSeasonCompactResults",[dict(game,WScore=75)])
            with self.assertRaises(ValueError):
                check(root,2026,date(2026,3,15),2)


if __name__=="__main__":
    unittest.main()
