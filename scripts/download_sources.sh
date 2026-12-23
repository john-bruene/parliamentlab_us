#!/bin/sh
# Fetch the non-Voteview sources into .data_cache/ (gitignored, disposable).
#
#   congress-legislators   biography, terms, party, caucus (public domain)
#   GovInfo BILLSTATUS     sponsors, cosponsors, amendments, policy area
#                          (US Government work, public domain; from the 108th)
#   thelawmakers.org       bill counts for the 107th, which BILLSTATUS lacks
#   Census cartographic    state outlines for the map (public domain)
#   flagcdn.com            state flags (public domain)
#
# Six downloads run at a time. Files already on disk are skipped; to refresh
# the sitting Congress, delete .data_cache/billstatus/119-*.zip first.
cd "$(dirname "$0")/.." || exit 1
C=.data_cache
mkdir -p $C/billstatus $C/bio www/state_flags

list() {
  L=https://unitedstates.github.io/congress-legislators
  echo "$L/legislators-current.json $C/bio/legislators-current.json"
  echo "$L/legislators-historical.json $C/bio/legislators-historical.json"
  echo "https://www2.census.gov/geo/tiger/GENZ2023/shp/cb_2023_us_state_20m.zip $C/bio/states.zip"
  W=https://thelawmakers.org/wp-content/uploads/2025
  echo "$W/06/CELHouse93to118-REVISED-06.26.2025.xlsx $C/bio/CELHouse.xlsx"
  echo "$W/03/CELSenate93to118.xls $C/bio/CELSenate.xls"
  echo "https://flagcdn.com/w320/us.png www/us_flag.png"
  for s in al ak az ar ca co ct de fl ga hi id il in ia ks ky la me md ma mi mn ms mo mt ne nv nh nj nm ny nc nd oh ok or pa ri sc sd tn tx ut vt va wa wv wi wy; do
    echo "https://flagcdn.com/w80/us-$s.png www/state_flags/$s.png"
  done
  for t in hr s hres sres hjres sjres hconres sconres; do for c in $(seq 108 119); do
    echo "https://www.govinfo.gov/bulkdata/BILLSTATUS/$c/$t/BILLSTATUS-$c-$t.zip $C/billstatus/$c-$t.zip"
  done; done
}

list | xargs -P 6 -n 2 sh -c '
  [ -s "$2" ] && exit 0
  if curl -fsSL --retry 3 --max-time 600 -o "$2.part" "$1"; then mv "$2.part" "$2"
  else rm -f "$2.part"; echo "FAILED $1"; fi' _
echo "done: $(ls $C/billstatus/*.zip | wc -l | tr -d " ") of 96 bill files, $(du -sh $C/billstatus | cut -f1)"
