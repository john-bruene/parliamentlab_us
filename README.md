# ParliamentLab US

An interactive application for exploring how members of the US House and Senate vote, from January 2001 to December 2026. It is the sister project of [ParliamentLab](https://parliamentlab.eu), which does the same for the European Parliament, and it uses the same five steps, the same methods and most of the same code.

Democrats and Republicans disagree. That is not the interesting part. The app looks for the groups inside the parties: who keeps voting together, who sits apart, and how that has changed over thirteen Congresses. Click any politician in any chart to see who it is.

## Run it

```r
shiny::runApp(".")
```

Packages: shiny, shinythemes, DT, plotly, shinyBS, shinyjs, reactable, bslib, shinycssloaders, ggplot2, dplyr, tidyr, cluster, clusterCrit, sortable, umap, dbscan, FactoMineR, packcircles, ggiraph, sf, sparkline, scales, gridExtra, mclust.

Portraits (62 MB) are not in the repository. `Rscript scripts/download_portraits.R` fetches them once. They have to be on disk when the app is deployed.

## Rebuild the data

```sh
Rscript scripts/build_us_data.R          # Voteview: votes, members, scores
./scripts/download_sources.sh            # biographies, bills, map (about 800 MB, three minutes)
python3 scripts/parse_billstatus.py      # bills -> two small tables
Rscript scripts/build_app_data.R         # one file per chamber and Congress
Rscript scripts/precompute_all.R         # clusters, trend, map
```

The bill archives in `.data_cache/billstatus/` can be deleted once they are parsed.

## Where the data come from

| Source | What | Covers |
| --- | --- | --- |
| [Voteview](https://voteview.com) | roll calls, members, NOMINATE scores | all |
| [congress-legislators](https://github.com/unitedstates/congress-legislators) | names, birthdays, terms, caucus | all |
| [GovInfo BILLSTATUS](https://www.govinfo.gov/bulkdata/BILLSTATUS) | sponsors, cosponsors, amendments, policy areas | 108th on |
| [Center for Effective Lawmaking](https://thelawmakers.org) | bills written, passed, enacted | 107th only |
| [unitedstates/images](https://github.com/unitedstates/images) | portraits | 1,280 of 1,506 members |

## Where it differs from the EU version, and why

**The recommended clustering.** UMAP with HDBSCAN, which works well in the European Parliament, finds two clusters in Congress: the parties. The default here is K-Means on the NOMINATE map, the method FiveThirtyEight used. The number of groups is set separately for each term. It is the largest number from four to eight that keeps coming back when the members are resampled 100 times (average recovery of at least 0.80, no group under 0.60). In the 115th Senate no number passes, so the most stable one is used. UMAP, MCA, PAM and HDBSCAN are all still there in Step 4.

**NOMINATE is not computed here.** Voteview publishes the scores. The app offers the one for a single Congress (Nokken-Poole, the default) and the one for a whole career (DW-NOMINATE).

**Attendance and loyalty.** Attendance counts only votes held while someone was in office, and an absence counts as an absence. Loyalty is worked out over votes actually cast. The EU version counts recorded absences differently in both. Independents are compared with the party they caucus with.

**One row per person.** Someone who changed party during a term appears once, under the party they cast most of their votes with. Delegates without a vote on final passage are left out. Members who cast fewer than a quarter of the votes get no position, because a score from a handful of votes is noise.

## On a phone

There is one app, not two. Below 768 pixels `www/mobile.css` turns the steps into a tab bar at the
bottom, keeps the Congress and chamber picker at the top, and stacks everything else. `www/mobile.js`
tells the server that it is talking to a phone, and `on_phone()` in `R/politicians.R` then draws the
charts for a narrow screen. A new chart should go through `clickable()`, which takes care of titles,
legend and taps.

## Deploy

`Rscript scripts/deploy.R` uploads the last commit, plus the portraits, to Posit Connect Cloud. The
landing page in `docs/` is served by GitHub Pages and updates with every push to `main`.

## Known gaps

- The 107th Congress has no policy areas, so no topic scores and no radar chart, and its activity index rests on fewer counts.
- Many Senate votes are on nominations, which have no policy area, so fewer topics are available there.
- Topic scores are shares of yea votes. The majority decides what comes to the floor, so the parties swap places when control changes.
- Which questions reach a recorded vote has changed since 2001. Part of any trend may be the agenda rather than the members.

## Tests

```r
testthat::test_dir("tests/testthat")
```

They check that every name the app looks up is spelled the way the data spell it, recompute attendance and loyalty from the raw votes, and compare the tallies with the official ones.

## Author and license

ParliamentLab US is developed by John F. Brüne and released under the MIT license. To cite it, see
`CITATION.cff`. The article on the EU version is by John F. Brüne, Sophie Potts and Elisabeth
Bergherr, *European Political Science* (2026), [doi:10.1017/S1682098326100629](https://doi.org/10.1017/S1682098326100629).
