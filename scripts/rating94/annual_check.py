"""Validate a staged men's regular season before considering its use."""
import hashlib
import json
import sys
from datetime import date, datetime
from pathlib import Path
from coverage import read, index, require, possessions


def check(folder, year, cutoff, seed_count):
    files = ["MRegularSeasonDetailedResults","MRegularSeasonCompactResults",
             "MTeamConferences","MTeams","MNCAATourneySeeds","MSeasons"]
    hashes = {f:hashlib.sha256((folder/(f+".csv")).read_bytes()).hexdigest() for f in files}
    def season(name):
        return [r for r in read(folder/(name+".csv")) if r["Season"]==str(year)]
    metadata = season("MSeasons")
    require(len(metadata)==1 and cutoff.year==year,"Wrong season")
    day0 = datetime.strptime(metadata[0]["DayZero"],"%m/%d/%Y").date()
    last = (cutoff-day0).days
    keys = ["DayNum","WTeamID","LTeamID"]
    detailed = index(season(files[0]),keys)
    compact = index(season(files[1]),keys)
    require(detailed and detailed.keys()==compact.keys(),"Inconsistent game keys")
    require(max(int(k[0]) for k in detailed)==last,"Incomplete or post-cutoff release")
    roster = index(season("MTeamConferences"),["TeamID"])
    known = index(read(folder/"MTeams.csv"),["TeamID"])
    participants = set()
    for k,r in detailed.items():
        require(all(r[field]==value for field,value in compact[k].items()),"Result changed")
        require(0<=int(k[0])<=last and k[1]!=k[2] and int(r["WScore"])>int(r["LScore"])
                and int(r["NumOT"])>=0 and r["WLoc"] in ("A","H","N"),"Invalid game")
        require(possessions(r)>0,"Invalid possession count")
        participants.update(k[1:])
    require(all((t,) in roster and (t,) in known for t in participants),"Unknown team")
    seeds = season("MNCAATourneySeeds")
    require(len(index(seeds,["TeamID"]))==seed_count and len(index(seeds,["Seed"]))==seed_count
            and all(r["TeamID"] in participants for r in seeds),"Incomplete tournament field")
    return dict(year=year,cutoff=str(cutoff),games=len(detailed),teams=len(participants),
                seeds=len(seeds),sha256=hashes)


if __name__=="__main__":
    print(json.dumps(check(Path(sys.argv[1]),int(sys.argv[2]),date.fromisoformat(sys.argv[3]),
                           int(sys.argv[4])),indent=2))
