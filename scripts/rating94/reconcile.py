"""Classify existing discrepancies without choosing winners by model performance."""
from collections import Counter
from datetime import date
from pathlib import Path
import sys
from coverage import read, write, require, index


def reconcile(audit,raw,out):
    extra = list(read(audit/"unpaired.csv"))
    used = set()
    rows = []
    all_games = list(read(audit/"games.csv"))
    games = [r for r in all_games if r["status"]=="disagreement"]
    for year in sorted({r["year"] for r in games}):
        schedule = index(read(raw/f"mbb_schedule_{year}.csv"),["game_id"])
        for g in (r for r in games if r["year"]==year):
            matches = [r for r in extra if r["year"]==year and {r["team"],r["opponent"]}=={g["w"],g["l"]}
                       and abs((date.fromisoformat(r["date"])-date.fromisoformat(g["date"])).days)<=1]
            require(len(matches)==1,"Ambiguous conflict")
            e = matches[0]
            require(e["game"] not in used,"Repeated conflict")
            used.add(e["game"])
            s = schedule[e["game"],]
            score = {s["home_id"]:int(float(s["home_score"])),s["away_id"]:int(float(s["away_score"]))}
            box = {e["team"]:int(e["score_a"]),e["opponent"]:int(e["score_b"])}
            archive = {g["w"]:int(g["ws"]),g["l"]:int(g["ls"])}
            rows.append(dict(year=year,game=e["game"],schedule_matches="box" if score==box else
                "archive" if score==archive else "neither",winner_changed=box[g["w"]]<=box[g["l"]]))
    print(Counter(r["schedule_matches"] for r in rows),sum(r["winner_changed"] for r in rows))
    # Documented suspended games only. Do not expand the global date tolerance.
    suspended = {"400843655": ("2016-01-11","2016-01-20"),
                 "401418130": ("2022-02-28","2022-01-27")}
    remaining = [e for e in extra if e["game"] not in used and e["both_in_archive"]=="1"]
    require({e["game"] for e in remaining}==set(suspended),"Review unmatched games")
    for e in remaining:
        espn,other = suspended[e["game"]]
        score = {e["team"]:e["score_a"],e["opponent"]:e["score_b"]}
        hits = [g for g in all_games if g["date"]==other and g["status"]=="absent"
                and {g["w"]:g["ws"],g["l"]:g["ls"]}==score]
        require(e["date"]==espn and len(hits)==1,"Suspended game changed")
        rows.append(dict(year=e["year"],game=e["game"],schedule_matches="suspended",
                         winner_changed=False))
    print("Unmatched archive games",sum(g["status"]=="absent" for g in all_games)-len(remaining))
    write(out,rows)


if __name__=="__main__":
    reconcile(*(Path(p) for p in sys.argv[1:]))
