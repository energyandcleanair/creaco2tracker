# Nowcast accuracy verification

This report scores historical nowcasts against later **final** data. It is
informational. CI fails only when a run or summary is missing, not when
accuracy moves.

It is separate from the master-versus-HEAD `get_co2` comparison. Both can run
on the same pull request.

## Fully informed reference

The fully informed reference is **not** package version `master`. Both the PR
and `master` vintages are scored against the same reference.

That reference is one `get_co2()` run with:

- no publication-lag masking (`DATA_MASKING_NONE`)
- monthly output only (`downscale_daily = FALSE`)
- latest available source data as of the workflow `date_to`

A month is treated as final when it is present with a finite value in both the
unprojected Eurostat CO2 layer (`get_co2_from_eurostat_cons`) and the published
final series. Months that still need a nowcast are not scored as truth.

The report records:

- reference as-of date
- sources included
- country-sector-fuel coverage
- confirmation that scored months are final, not estimated
- a reference identity hash used in `master` vintage caches

Primary merge score: this tracker reference. Overlapping external CO2 series
are supporting checks only. A later CREA estimate is not used as truth if it
can still contain nowcast error.

## Layers

The report reads monthly CO2 tables the pipeline already writes:

| Layer | Pipeline stage | Role |
| --- | --- | --- |
| Unprojected Eurostat CO2 | `get_co2_from_eurostat_cons` | Known-at-vintage energy converted to CO2 |
| Projected through latest month | `project_until_now` | After projection / nowcast |
| Published final series | `final` | Published tracker output |

There is no separate layer framework. Missing layers on an older package
version are omitted from that version's scores.

## Vintages

Eligible vintages are calendar month-ends that:

- use the revision-analysis month-end convention
- are old enough that every month scored at that vintage is covered by the
  fully informed reference
- are not in the locked verification set (for PR CI)

CI then takes 10% of the remaining pool, deterministically, stratified by
quarter so January-like, April-like, July-like, and October-like availability
regimes can all appear. The same vintages are used for `master` and the PR.

At each vintage the pipeline is replayed with `data_masking_as_of(vintage_date)`
and `date_to = vintage_date`. `date_to` alone is not sufficient: later Eurostat
months would leak.

Scored periods at each vintage:

- latest 1–3 months that were estimated at that vintage
- year-to-date through the latest of those months
- last full calendar year
- last full H1 (January–June)

## Locked verification set

**Assignment rule version 1:** a scoreable month-end date `d` is locked when

`(year(d) * 12 + month(d)) %% 10 == 0`.

The rule is applied independently to each month-end, so new months use the same
formula and a vintage is never moved out of the locked set. The 10% sample is
spread across years and calendar months, and therefore across quarters.

The locked set uses the same scoring rules as CI. It is not part of the pull
request report. Run it with workflow dispatch and `include_locked: true`.

## Metrics

For each version, layer, source, vintage, scored period, and
country-sector-fuel series:

- signed error (estimate − final) in Mt CO2
- absolute error in Mt CO2
- relative absolute error as a percentage of the final value
- coverage of scored months and missing final values

Last full year and last full H1 also include year-on-year trend error in
percentage points and whether estimated and final trends have the same
direction.

Summaries give each vintage equal weight: median absolute error (lead metric),
median relative absolute error, mean signed error, and the vintage IQR of
absolute error.

A smaller absolute error versus `master` is an accuracy improvement. Bias
alone is not.

## How to run

`fetch` warms `cache/` by running `scripts/compare_lib/collect_get_co2.R`,
the same `get_co2()` collector used by `scripts/compare`. Reference and
vintage jobs then reuse that cache.

```bash
scripts/nowcast_accuracy fetch --date-to YYYY-MM-DD
scripts/nowcast_accuracy collect-reference --date-to YYYY-MM-DD
scripts/nowcast_accuracy select --reference-dir .nowcast-accuracy/reference
scripts/nowcast_accuracy collect-vintage --version pr --vintage-date YYYY-MM-DD --ref HEAD
scripts/nowcast_accuracy collect-vintage --version master --vintage-date YYYY-MM-DD --ref origin/master
scripts/nowcast_accuracy score \
  --reference-dir .nowcast-accuracy/reference \
  --vintages-root .nowcast-accuracy/vintages
```

The GitHub Actions workflow `.github/workflows/nowcast-accuracy.yaml` does the
same split: one runtime image, one source-data fetch reused by every job,
parallel vintage replays, then a report-only PR comment plus artifacts
(`summary.md`, series scores, vintage/layer summaries, plots).

`master` vintage outputs are cached by `master` SHA, vintage date, and
reference identity.

## Tests

Targeted tests use fixtures and do not call `get_co2()`:

```r
devtools::test(filter = "nowcast-accuracy")
```
