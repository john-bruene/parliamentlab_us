# ParliamentLab US

Interactive application and study of roll-call voting behaviour in the US Congress,
107th through 119th Congress (2001 to present). Sister project to ParliamentLab EU.

Live at `parliamentlab.com` (planned). Landing page in `docs/`, app hosted separately.

---

## Relationship to the EU project

The EU version lives in a **separate repository**, `john-bruene/parliamentlab`. It is
published, archived on Zenodo under `10.5281/zenodo.21863149`, and cited in a
*European Political Science* article. **Do not modify it from this project.** Code that
is genuinely shared (seating geometry) was copied here, not linked.

Architecture, conventions and the analysis pipeline are deliberately kept close to the
EU version so the two are comparable. Where this project diverges, that is a decision,
not drift, and it is recorded below.

---

## Scope

| | |
| --- | --- |
| Period | 107th to 119th Congress, 2001 to present |
| Data pulled | **from the 103rd Congress (1993)**, deliberately wider than the display range |
| Chambers | OPEN: House only, or House and Senate |
| Unit of analysis | one member per Congress, as in the EU version's one MEP per legislature |

**Why the pull range is wider than the display range.** Rebuilding the data layer is the
expensive step; changing the display range is a parameter. If the 2001 onward series
turns out too flat to carry a narrative, the earlier Congresses are already on disk.

---

## Data sources

| Source | Role | Access |
| --- | --- | --- |
| Voteview (UCLA) | roll calls, members, **DW-NOMINATE, already computed** | bulk CSV, per Congress |
| unitedstates/congress-legislators | bioguide IDs, terms, party, district | GitHub, public domain |
| unitedstates/images | member portraits | GitHub, public domain |
| Census TIGER/Line | district shapefiles, per redistricting cycle | census.gov |
| Congress.gov API | bill metadata, sponsors, subjects | free API key |

**Decided: the published scores are the reference series, never re-estimated.** Voteview
publishes and maintains them. The EU version had to run W-NOMINATE because no published
estimates existed for the European Parliament. That does not apply here, and republishing
a rival series would only diverge from the one everyone else cites.

This does not forbid a *separate*, clearly labelled scaling fitted to a filtered agenda as
a sensitivity object. That is deferred, not ruled out: it costs a few hours of batch
precompute (roughly 700 fits across the Congress-by-threshold grid) and is only worth
paying once the interface shows whether the fixed-score panels feel inert beside the
moving ones. The measure layer already keys on the threshold, so adding it later needs no
rework.

**Verified against Voteview documentation (August 2026):**

- `nominate_dim1` is static across a member's whole career; `nokken_poole_dim1` treats
  each Congress as separate. Confirmed in the members data documentation and by
  measuring within-member variance, which is exactly zero for DW-NOMINATE.
- Cast codes 1/2/3 are Yea, 4/5/6 Nay, 7/8 Present, 9 Not Voting, 0 not a member.
- Presidential positions are carried in the chamber vote files.
- **Voteview's own polarization series uses `nominate_dim1`**, the static score. Since it
  cannot change within a member, that canonical series moves only through replacement.
  Carrying both variants therefore shows something the reference chart structurally
  cannot.
- The documentation does not state whether Nokken-Poole is comparable across Congresses.
  Its per-Congress spread rises 0.392 to 0.490 and tracks the static score's almost
  exactly, so it is not being renormalised per Congress. That is inference from the data,
  not a documented guarantee, and belongs in a footnote of any write-up.

**Decided: data is pulled, not bundled.** The EU repository ships 135 MB of raw files
because VoteWatch Europe shut down in 2022 and the sources would otherwise be
unrecoverable. Voteview is alive and maintained, so this repository stores only the
derived `.rds`/`.qs` files and the build script that regenerates them.

**Decided: access is by bulk CSV, not the `Rvoteview` package.** Voteview publishes
`members`, `rollcalls`, `votes` and `parties` per Congress at stable URLs, so a bulk pull
needs neither an API dependency nor a GitHub-only package install. Raw downloads are
cached in `.data_cache/`, which is disposable and never committed.

**Voteview records presidential positions as vote rows.** ICPSR 99912 and similar appear
in the chamber vote files. They are not members and are excluded by restricting each
matrix to that chamber's own member list. Left in, the President becomes a row of the
vote matrix.

---

## The central research question

The two-party split is not a finding. DW-NOMINATE's first dimension already captures it,
and clustering the full chamber will only reproduce it.

The interesting question is the one FiveThirtyEight asked of the 2024 House: **what types
of member exist inside each party, and how stable are those types over time?** Cluster
within parties, or partial out the party dimension first, then ask which factions appear,
which persist across Congresses, and which dissolve.

Across 13 Congresses that becomes a question about internal party structure: do the
factions inside each party sharpen, blur or reshuffle, and do the two parties behave
symmetrically in that respect. This is also the direct continuation of the EU version,
which looked for latent voting blocs rather than confirming the official groups.

The time axis is the spine of both the analysis and the interface. In the EU version the
legislature switcher is a filter; here it is the main control.

---

## Known pitfalls

**Roll-call composition artefact.** Over 25 years both the number and the type of
recorded votes changed substantially. Apparent shifts in structure may reflect which
motions reach a recorded vote rather than how members behave. This is the objection a
reviewer will raise first, and it applies to intra-party factions just as much as to the
overall split. Any claim about changing structure must be checked against it before it
becomes a headline finding.

**Cluster stability across Congresses.** Clusters found separately in each Congress are
not automatically comparable: labels are arbitrary, and a "faction" in the 110th is not
by construction the same object as one in the 115th. Deciding how to match clusters
across time, or whether to cluster the pooled data instead, is a real methodological
choice and needs to be made deliberately rather than by default.

**Redistricting.** District boundaries change each cycle. A historical map needs the
shapefile matching each Congress, not one current set.

**`.data_cache` has no eviction.** Carried over from the EU version: the cache is a
process-level environment, so memory grows monotonically as users touch more Congresses
and is only released when the worker restarts. With 13 Congresses instead of 4 this
matters more than it did. Size worker counts accordingly.

**Shiny is single-threaded per process.** A long-running UMAP or MCA call blocks every
other session on the same worker. More RAM prevents crashes, not queueing. The lever is
the number of worker processes.

---

## Layout

```
ui.R, server.R              the application
R/                          seating geometry and helpers
data/                       derived .rds / .qs, one file per Congress per chamber
docs/                       landing page served by GitHub Pages
scripts/build_us_data.R     pulls from Voteview and writes data/
scripts/                    other build and dev helpers
Dockerfile                  container build
```

Conventions carried over from the EU version: dev and build scripts live in `scripts/`
and never at the root; the repository root stays minimal; static assets in `www/`;
the landing page is independent of the app host so the app can move without breaking
any published URL.

---

## Deployment

Same pattern as the EU version, which is proven:

- landing page: `docs/` on GitHub Pages, custom domain `parliamentlab.com`
- app: separate host, currently Posit Connect Cloud for the EU version
- the landing page's main button is the only place the app URL appears, so changing
  hosts is a one-line edit and never invalidates a citation

---

## Status

Decided: period, pull range, Voteview as source, DW-NOMINATE consumed not recomputed,
separate repository, data pulled not bundled, bulk CSV access, both chambers pulled.

**Decided: the methodological choices are the interface, not hidden defaults.** This is a
tool for research decision making, so where a real choice exists the user makes it and
sees the consequence. That principle settles several of the items below by turning them
into controls rather than into positions the project has to take.

**Decided: both NOMINATE variants are offered, Nokken-Poole is the default.** The two are
not interchangeable, and the difference between them is itself a result. DW-NOMINATE is
constant per member across their whole career, so any chamber-level trend in it can only
come from members being replaced. Nokken-Poole re-estimates each member in each Congress,
so its trend carries replacement *and* sitting members changing. Shown together, the gap
between the two series separates the two mechanisms.

**Decided: non-voting delegates are dropped from every Congress.** They appear only in
103, 110, 111 and 116-119, because their voting rights were granted and repealed with
changes in House control. Keeping them would make the chamber's membership definition
change along the time axis for reasons unrelated to behaviour.

**Decided: intra-party structure offers both routes.** Cluster within party, and
residualise the first dimension then cluster, are both exposed as user choices rather
than one being chosen for the user. They answer different questions: the first asks what
types exist inside each party, the second additionally allows cross-party blocs to appear.

**Decided: no cluster matching across Congresses.** Analysis is split by Congress and
clusters are not linked across terms. Temporal evolution is carried instead by
chamber-level distributional measures, which are comparable across Congresses without
needing labels to be matched.

Open: which distributional measures carry the time series, and how they are protected
against the roll-call composition artefact, which bears on them directly; whether a
companion paper runs in parallel; release timing (US midterms 3 November 2026 as a
publicity window, not a deadline, since the content is historical and does not go stale).
