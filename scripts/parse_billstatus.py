#!/usr/bin/env python3
"""Turn the GovInfo BILLSTATUS zips into two small tables.

.data_cache/bills.csv     one row per bill: policy area, sponsor, outcome
.data_cache/activity.csv  one row per member, chamber and Congress: counts

Reads the zips in place, eight at a time. Run after download_sources.sh.
"""
import collections
import csv
import multiprocessing as mp
import pathlib
import sys
import xml.etree.ElementTree as ET
import zipfile

ROOT = pathlib.Path(__file__).resolve().parent.parent
CACHE = ROOT / ".data_cache"

LAWMAKING = {"hr", "s", "hjres", "sjres"}          # can become law
PASSED = {"8000": "House", "17000": "Senate"}      # passed/agreed to in ...
COUNTS = ["BILLS", "RESOLUTIONS", "COSPONSORED", "AMENDMENTS", "PASSED", "LAWS"]


def parse_zip(path: pathlib.Path):
    congress, kind = path.stem.split("-")
    chamber = "House" if kind.startswith("h") else "Senate"
    bills, activity = [], collections.Counter()
    with zipfile.ZipFile(path) as archive:
        for name in archive.namelist():
            if not name.endswith(".xml"):
                continue
            bill = ET.fromstring(archive.read(name)).find("bill")
            number = bill.findtext("number") or bill.findtext("billNumber")
            sponsor = bill.findtext("sponsors/item/bioguideId") or ""
            codes = {a.findtext("actionCode") for a in bill.iterfind("actions/item")}
            passed = {PASSED[c] for c in codes if c in PASSED}
            law = bill.find("laws/item") is not None
            bills.append([congress, kind.upper(), number,
                          bill.findtext("policyArea/name") or "", sponsor,
                          int(chamber in passed), int(law)])
            if sponsor:
                key = (congress, chamber, sponsor)
                activity[key + (("BILLS" if kind in LAWMAKING else "RESOLUTIONS"),)] += 1
                if kind in LAWMAKING:
                    activity[key + ("PASSED",)] += chamber in passed
                    activity[key + ("LAWS",)] += law
            for item in bill.iterfind("cosponsors/item"):
                if item.findtext("sponsorshipWithdrawnDate"):
                    continue
                activity[(congress, chamber, item.findtext("bioguideId"), "COSPONSORED")] += 1
            for amendment in bill.iterfind("amendments/amendment"):
                who = amendment.findtext("sponsors/item/bioguideId")
                if who:
                    side = "House" if (amendment.findtext("type") or "").startswith("H") else "Senate"
                    activity[(congress, side, who, "AMENDMENTS")] += 1
    return bills, activity


def main() -> int:
    paths = sorted((CACHE / "billstatus").glob("*.zip"), key=lambda p: -p.stat().st_size)
    if len(paths) < 96:
        print(f"only {len(paths)} of 96 zips present; run download_sources.sh first", file=sys.stderr)
        return 1
    bills, activity = [], collections.Counter()
    with mp.Pool(8) as pool:
        for b, a in pool.imap_unordered(parse_zip, paths):
            bills += b
            activity.update(a)
    with open(CACHE / "bills.csv", "w", newline="") as f:
        out = csv.writer(f)
        out.writerow(["congress", "type", "number", "policy_area", "sponsor", "passed", "law"])
        out.writerows(sorted(bills))
    people = collections.defaultdict(dict)
    for (congress, chamber, who, what), n in activity.items():
        people[(congress, chamber, who)][what] = n
    with open(CACHE / "activity.csv", "w", newline="") as f:
        out = csv.writer(f)
        out.writerow(["congress", "chamber", "bioguide_id"] + COUNTS)
        for key in sorted(people):
            out.writerow(list(key) + [people[key].get(c, 0) for c in COUNTS])
    print(f"{len(bills)} bills, {len(people)} member-terms")
    return 0


if __name__ == "__main__":
    sys.exit(main())
