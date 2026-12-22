"""Audit the D1 regular-season archive. Only writes to a fresh research folder."""
import csv
import hashlib
import sys
from collections import Counter, defaultdict
from datetime import datetime, timedelta
from pathlib import Path

FINAL = "ce1c4fa360d16d8e914498451b98cdd2082613f9"
EARLY = "6471d601d5c7ab261bb32a8634361db6a14a2e87"
YEARS = [str(y) for y in range(2008, 2027) if y != 2020]


def require(condition, message):
    if not condition:
        raise ValueError(message)


def read(path):
    with path.open(encoding="utf-8-sig", newline="") as f:
        yield from csv.DictReader(f)


def write(path, rows):
    with path.open("x", newline="") as f:
        writer = csv.DictWriter(f, fieldnames=rows[0])
        writer.writeheader()
        writer.writerows(rows)


def index(rows, columns):
    result = {}
    for r in rows:
        k = tuple(r[c] for c in columns)
        require(k not in result, f"Repeated key {k}")
        result[k] = r
    return result


def possessions(row):
    total = 0
    for side in "WL":
        a = {k: int(row[side+k]) for k in
             ("FGM","FGA","FGM3","FGA3","FTM","FTA","TO","OR","Score")}
        require(min(a.values()) >= 0 and a["FGM3"] <= a["FGM"] <= a["FGA"]
                and a["FGM3"] <= a["FGA3"] <= a["FGA"] and a["FTM"] <= a["FTA"]
                and a["Score"] == 2*a["FGM"] + a["FGM3"] + a["FTM"], "Invalid scoring")
        total += a["FGA"] - a["OR"] + a["TO"] + .475*a["FTA"]
    return total/2


def resolve(votes):
    result = {}
    for team, counts in votes.items():
        require(counts and max(counts.values()) >= 3 and max(counts.values()) >= .75*sum(counts.values()),
                f"Insufficient or conflicting evidence for {team}: {counts}")
        result[team] = counts.most_common(1)[0][0]
    require(len(set(result.values())) == len(result), "Crosswalk collision")
    return result


def audit(root, raw, out):
    for line in Path(__file__).with_suffix(".sha256").read_text().splitlines():
        expected, name = line.split()
        require(hashlib.sha256((root/name).read_bytes()).hexdigest()==expected, name)
    manifest = index(read(raw/"manifest.csv"),["file"])
    for year in YEARS:
        for kind in ("team_box", "mbb_schedule"):
            name = f"{kind}_{year}.csv"
            require(hashlib.sha256((raw/name).read_bytes()).hexdigest() ==
                    manifest[name,]["sha256"], f"ESPN checksum mismatch {name}")
    out.mkdir()
    key = ["Season","DayNum","WTeamID","LTeamID"]
    def archive(version):
        return index((r for r in read(root/version/"MRegularSeasonDetailedResults.csv")
                      if r["Season"] in YEARS),key)
    final, early = archive(FINAL), archive(EARLY)
    require(early.keys() <= final.keys(), "Missing overlap")
    conf = index(read(root/FINAL/"MTeamConferences.csv"),["Season","TeamID"])
    teams = index(read(root/FINAL/"MTeams.csv"),["TeamID"])
    seasons = index(read(root/FINAL/"MSeasons.csv"),["Season"])
    summary, links, games, exceptions = [], [], [], []
    for year in YEARS:
        zero = datetime.strptime(seasons[year,]["DayZero"],"%m/%d/%Y").date()
        cutoff = str(zero+timedelta(days=132))
        schedule = [s for s in read(raw/f"mbb_schedule_{year}.csv")
                    if s["game_date"][:10]<=cutoff and s["status_type_name"]=="STATUS_FINAL"]
        scores = defaultdict(list)
        for r in schedule:
            if not r["home_score"] or not r["away_score"]:
                continue
            h,a = int(float(r["home_score"])),int(float(r["away_score"]))
            teams_by_score = (r["home_id"],r["away_id"])
            scores[r["game_date"][:10],max(h,a),min(h,a)].append(
                teams_by_score if h>a else teams_by_score[::-1])
        subset = [(k,r) for k,r in final.items() if k[0]==year]
        scheduled = {(day,w,l,ws,ls) for (day,ws,ls),rows in scores.items() for w,l in rows}
        support = Counter()
        votes = {r[s+"TeamID"]:Counter() for k,r in subset for s in "WL"}
        for k,r in subset:
            require(0<=int(k[1])<=132 and k[2]!=k[3] and int(r["WScore"])>int(r["LScore"])
                    and r["WLoc"] in ("A","H","N"), "Invalid game")
            matches = scores[str(zero+timedelta(days=int(k[1]))),int(r["WScore"]),int(r["LScore"])]
            if len(matches)==1:
                for t,e in zip(k[2:],matches[0]):
                    votes[t][e]+=1
        mapping = resolve(votes)
        ids = set(mapping.values())
        box = [r for r in read(raw/f"team_box_{year}.csv") if r["game_date"][:10]<=cutoff]
        index(box,["game_id","team_id"])
        counts = Counter(r["team_id"] for r in box)
        for t,e in mapping.items():
            links.append(dict(year=year,team=teams[t,]["TeamName"],archive_id=t,espn_id=e,
                              conference=conf[year,t]["ConfAbbrev"],matches=votes[t][e],conflicts=sum(votes[t].values())-votes[t][e],boxes=counts[e]))
        pairs = defaultdict(list)
        for r in box:
            pairs[r["game_id"]].append(r)
        sources = defaultdict(list)
        screened, excluded, outside = set(), set(), set()
        for game, rows in pairs.items():
            require(len(rows)==2, f"Box rows {game}")
            a,b = rows
            i,j = a["team_id"],b["team_id"]
            require(i==b["opponent_team_id"] and j==a["opponent_team_id"],game)
            if min(counts[i],counts[j])>=15:
                screened.add(game)
            elif {i,j} <= ids:
                excluded.add(game)
            else:
                outside.add(game)
            w,l = sorted(rows,key=lambda r:-int(r["team_score"]))
            sources[w["team_id"],l["team_id"],int(w["team_score"]),int(l["team_score"])].append(
                (w["game_date"][:10],game))
        by_id = {v:k for k,v in mapping.items()}
        calendar = defaultdict(list)
        for game, rows in pairs.items():
            calendar[tuple(sorted(r["team_id"] for r in rows))].append(rows[0]["game_date"][:10])
        matched, season = set(), []
        for k,r in subset:
            date = zero+timedelta(days=int(k[1]))
            w,l = mapping[k[2]],mapping[k[3]]
            if (str(date),w,l,int(r["WScore"]),int(r["LScore"])) in scheduled:
                support.update([w,l])
            candidates = [g for d,g in sources[w,l,int(r["WScore"]),int(r["LScore"])]
                          if abs((datetime.fromisoformat(d).date()-date).days)<=1]
            if len(candidates)>1:
                print("Review rematch",year,date,w,l,candidates)
                candidates = [g for d,g in sources[w,l,int(r["WScore"]),int(r["LScore"])] if d==str(date)]
                require(len(candidates)==1,"Unresolved rematch")
            require(len(candidates)<=1,"Ambiguous rematch")
            game = candidates[0] if candidates else ""
            if game:
                require(game not in matched,"Reused box")
                matched.add(game)
            if k in early:
                require(all(r[v]==early[k][v] for v in ("WLoc","WScore","LScore","NumOT")), "Result changed")
            p = possessions(r)
            nearby = any(abs((datetime.fromisoformat(d).date()-date).days)<=1
                         for d in calendar[tuple(sorted((w,l)))])
            season.append(dict(year=year,date=date,w=w,l=l,ws=r["WScore"],ls=r["LScore"],
                location={"A":-1,"H":1,"N":0}[r["WLoc"]],poss=p,ot=r["NumOT"],box=game,
                status=("short" if game in excluded else "matched" if game else
                        "disagreement" if nearby else "absent"),
                archive_w=k[2],archive_l=k[3],
                **{side+stat:r[side+stat] for side in "WL" for stat in ("FGA","OR","TO","FTA")},
                version_change=int(k in early and early[k]!=r),
                poss_change=int(k in early and abs(possessions(early[k])-p)>1e-8)))
        require(excluded==matched-screened, "Unverified short season")
        for game in sorted(screened-matched):
            a,b = pairs[game]
            exceptions.append(dict(year=year,game=game,date=a["game_date"],team=a["team_id"],
                opponent=b["team_id"],score_a=a["team_score"],score_b=b["team_score"],
                both_in_archive=int(all(x["team_id"] in by_id for x in (a,b)))))
        for team,espn in mapping.items():
            require(support[espn]>=3, f"Missing schedule support {team}")
        games.extend(season)
        summary.append(dict(year=year,raw=len(pairs),screened=len(screened),outside=len(outside),
            short=len(excluded),absent=sum(r["status"]=="absent" for r in season),
            disagreement=sum(r["status"]=="disagreement" for r in season),other=len(screened-matched),
            archive=len(season),eligible=sum(40<=r["poss"]<=110 for r in season)))
    write(out/"coverage.csv",summary)
    write(out/"mapping.csv",links)
    write(out/"games.csv",games)
    write(out/"unpaired.csv",exceptions)
    print({k:sum(r[k] for r in summary) for k in list(summary[0])[1:]})
    print("Overlap, changed lines, changed possessions",len(early),
          sum(r["version_change"] for r in games),sum(r["poss_change"] for r in games))


if __name__=="__main__":
    audit(*(Path(p) for p in sys.argv[1:]))
