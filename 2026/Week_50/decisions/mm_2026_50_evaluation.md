# MM 2026 W50 — evaluation (tables only)

## Step 2 — Evidence Scorecard: criteria (declared 2026-12-13 15:30, before any score)

| ID | Criterion (pass/fail) |
|---|---|
| E1 | Base rate: the effect sits outside what the instrument makes typical (a label-permutation null on the same rows, 10,000 draws; pass if <= 1% of draws reach the observed statistic) |
| E2 | Strata: same direction and >= half the size in each stratum: filled vs blank retweet block; non-"RT @" rows only; leave-one-day-out (each of the 13 days) |
| E3 | Size a reader feels: >= 5 pp absolute difference, 95% interval excluding 0 |
| E4 | One member: survives dropping duplicate texts and every "RT @" row that shares a source account with another row |
| E5 | Wording: the claim holds when worded to what the fields record ("classified as", "recorded"), with no undocumented definition carrying it |

## Candidates

| ID | Candidate | Statistic |
|---|---|---|
| A | Tweets classified male were more often classified Humor | Humor share, male minus female (pp) |
| B | The category mix changed between the days before Dec 31 and Dec 31 - Jan 2 | Largest category-share change (pp) and chi-square |
| C | The category mix is the same in every region | Max regional deviation from overall share vs a region-label null (narrowness claim needs the null) |
| D | Retweets by category | killed at Phase 0 |

## Scores

| Candidate | E1 | E2 | E3 | E4 | E5 | Verdict | Evidence pointer |
|---|---|---|---|---|---|---|---|
| A | pass: 0 of 10,000 permuted gaps reach 10.7 pp (99th pct ~2.6); largest of the 10 category gaps | pass: 9.6 / 12.1 by block; 11.2 non-RT (7.7 RT-only); 12.6 / 9.4 before / from Dec 31; leave-one-day-out 10.1-11.6 | pass: 10.7 pp [8.5, 12.9] | pass: 10.7 pp [8.5, 12.9], n = 4,975 | pass with disclosure: "classified as"; gender and category coding undocumented, possibly by the same contributors | SURVIVES | decision record s3 A |
| B | pass: chi-square 43.9, df 9 | fail: Humor +1.1 inside the filled block vs +4.2 inside the blank block; the split crosses the block boundary | fail: largest change 4.0 pp (Humor) | not run | — | KILLED (E2, E3) | decision record s3 B |
| C | fail: max regional deviation 2.03 pp; 52% of region-label permutations at or below it -- no narrower than chance | — | — | — | — | KILLED (E1); "no detectable regional difference" possible context clause only | decision record s3 C |
| D | — | — | — | — | — | KILLED (Phase 0): systematic missingness; one tweet = 30.1% of recorded retweets | decision record s2 (2), (5) |

## Notes on A

| Item | Value | Pointer |
|---|---|---|
| Humor share | male 640 / 2,512 = 25.5%; female 369 / 2,490 = 14.8% | s3 A |
| Mirror category | Personal Growth: female 39.1%, male 32.0% (-7.1 pp) | s3 A |
| Per-day gap | -2.3 to 36.4 on small days: no per-day claim | s3 A |
| Runs | pandas (10,000 draws) and cloud R 4.3 smoke test (2,000 draws) agree; Mac run (10,000) pending | s3 |

## Step 3 — mirror tally (printed from archive headers, 2026-12-13)

| # | Hero (date) | Family |
|---|---|---|
| 1 | TT 2026 W49 typographic tie groups (12-07) | table / typographic |
| 2 | MM 2026 W49 paired count bars (12-06) | bars |
| 3 | SWD 2026-12 ternary arrow plot (12-01) | ternary |
| 4 | TT 2026 W48 collection matrix (11-30) | table / matrix |
| 5 | MM 2026 W48 two-record ledger (11-29) | table |
| 6 | TT 2026 W47 mirrored reuse-class bars (11-24) | bars |
| 7 | MM 2026 W47 paired rate bars on 0-100% track (11-23) | bars |
| 8 | MM 2026 W46 two-panel bars, one axis (11-17) | bars |
| 9 | TT 2026 W45 provenance split + paired grade ledger | table |
| 10 | MM 2026 W45 three-panel unit grids (11-09) | units |
| Window 10 | bars 4, table 4, ternary 1, units 1 | |
| Last 4 | table 2, bars 1, ternary 1: no family 3x | |
| MM-only last 4 | bars 3 of 4 (W49, W47, W46) | bars carry the burden of proof; wild-card finalist genuinely tested |

## Step 3 — rejection gate

| Concept | Reason (data / story) | Kills concept or framing? |
|---|---|---|
| S4 gender composition of Humor tweets (63% male) | wrong denominator: depends on the near-50/50 sample balance, whose design is undocumented | concept |
| W2 mosaic (width = gender n) | widths 2,490 vs 2,512 carry no information; the geom drawn is two stacked bars (fails the wild-card exclusion) | concept |
| R4 progressive reveal (gender-blind mix first) | panel 1 is the same variable re-cut (contradiction-test kill) | framing (the all-category context survives in R1 / W4) |
| W3 type sized by share | a 10.7 pp gap is not decodable from glyph size | concept |

## Step 5 — cheap-render rule (FROZEN 2026-12-13 15:47, before any render)

Finalists: R1 paired dots (10 categories) | W4 female-vs-male share scatter, labelled equal-share diagonal | T2 per-100 unit grids per classification (row-wise fill) | B0 control: Humor-only paired bars.
Scaffolding identical: 10 x 7 in, 320 dpi, ragg, cream #F5F3EE, one accent #722F37 for Humor only, both classifications neutral (stone #7A7068 marks, #655C55 labels), same placeholder title / subtitle / caption, DM Sans stand-in fonts (sandbox). Copy is a placeholder; it is not judged here.

| ID | Pass condition (observable on the full-size PNG) |
|---|---|
| C1 | Within-classification denominator stated at the marks or axes ("% of tweets classified male / female") |
| C2 | Humor is the visually dominant mark, and the 10.7-point gap is stated at the marks |
| C3 | 25.5% and 14.8% and the direction are represented correctly; any unit rounding is stated |
| C4 | Classifications share one neutral encoding; only Humor carries the accent; "classified" wording at the marks or axes |
| C5 | The other seven categories' smallness (each under 1.5 points; max 1.34) is shown by marks or one annotation |
| C6 | No redundant encoding, legend, decorative mark or avoidable decoding step |

| Outcome | Rule |
|---|---|
| C1-C4 | gates: any fail eliminates |
| 2+ survive | compare C5, C6; tie-break = fewer decoding elements (no novelty or recency preference) |
| 1 survives | it is the hero |
| none survive | split scaffold defects (fix once across all, re-render) from encoding failures (verdict stands); never loosen criteria |
| W4 | the three largest gaps (Humor, Personal Growth, Health & Fitness) distinguishable; the seven may share one label |
| T2 | grid counts by largest remainder within each classification; exact % in labels |
| missing element | a render missing an element this rule allows is completed before any verdict, logged by timing |

Copy notes (from review, verified): "no more than 1.3 points" is false (Career 1.34) -> "under 1.5 points"; "in New Year's resolutions" -> "in New Year's resolution tweets" (record, not world).

## Step 5 — cheap-render verdicts (full-size PNGs, 3200 x 2240; 400 px diagnostic after)

Scaffold fixes before any verdict (logged by timing, applied to all four): titles moved to plot_annotation (W4's equal-aspect panel clipped the title); shared theme applied before panel tweaks (T2 collapsed; axis text leaked); wrapped background set to cream (white side bands); W4 Humor label and B0 note moved off the diagonal / axis title.

| Render | C1 | C2 | C3 | C4 | C5 | C6 | Decoding elements |
|---|---|---|---|---|---|---|---|
| R1 paired dots | pass: axis "% of tweets in each classification" | pass | pass | pass: one neutral hue, open/filled shape, Humor accent | pass (marks) | pass | 1 (open/filled key) |
| W4 equal-share scatter | pass: axes per classification | pass | pass | pass: classifications are the axes | pass (marks + one label) | pass | 1 (the diagonal) |
| T2 unit grids | pass: "each grid = 100 tweets in that classification" | pass | pass: rounding stated (15, 26) | pass | pass (annotation) | pass | 1 (grid = 100) |
| B0 Humor-only bars | pass: axis "% of tweets in each classification" | pass | pass | pass: both bars Humor accent, classifications by label | pass (annotation) | pass | 0 |
| Rule result | all four pass C1-C4 and C5-C6 -> tie-break (fewer decoding elements) -> **B0** | | | | | | |

Issue found at verdict, NOT in the frozen criteria (post-hoc, logged 2026-12-13 ~16:05): B0 and T2 say "the other seven categories", which hides Personal Growth (-7.1) and Health & Fitness (-3.9) from the reader, so neither image can carry "biggest" in the title. B0 needs either a headline without "biggest" or an annotation naming both. Rule result preserved; Steven decides.
400 px diagnostic: all four legible at thumbnail; W4 and R1 labels small but readable; no gate changes.

## Selection (logged 2026-12-13 15:49, after the verdicts)

| Decision | Alternatives | Criterion | Verdict | Evidence pointer |
|---|---|---|---|---|
| Hero geometry | B0 (rule result), R1, T2 | editorial override: analytical completeness -- W4 shows the invariant (seven on the line) and the three gaps as marks; B0 states them in text | **W4**, override; B0's rule result preserved above | Steven's forwarded review, 15:49 |
| W4 refinements | "same share in both"; "within 1.5 points of the line" | misreading: distance from a diagonal reads as perpendicular | "Equal shares"; "differed by less than 1.5 points" | review, verified |
| Hero canvas | 10 x 7 (cheap render) | coord_equal letterbox: left edge at the 20 pt margin | 10 x 9.1 in, x axis 0-56% (1:1 kept) for right-side labels | decision record s4 (left edge guard) |
| Process note for Step 11 | — | tie-break "fewer decoding elements" applies only when survivors carry equivalent evidence | queue candidate, not a rule change | archive entry |
