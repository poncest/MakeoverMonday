# MM 2026 W52: evaluation (tables only)

## Enrichment gates (rule: mm_2026_52_enrichment_rule.md)
| Gate | Result | Verdict |
|---|---|---|
| G1 one series | CDC via OWID number-of-measles-cases, 1938-2026, 0 gaps | PASS |
| G2 agreement | 7 of 10 overlap years within 2%; 1992 (-3.4%), 1994 (-6.6%), 1997 (+2.2%) quarantined; no claim uses them | PASS with quarantine |
| G3 provisional | 2026 = 9,210 through Dec 17; 2025 = 2,289, both preliminary | PASS |
| G4 record | "Most since 1991" is 433 cases from being overtaken; last weekly gain 1,382 | FAIL as copy: do not use |
| G5 states 2025-26 | CDC by-state file not downloaded | FAIL: no state claim |
| G6 rate | Not collected | Counts only |

## Scorecard (criteria: base rate, falsification, not already published, survives the final 2026 count; written with the scores, not frozen beforehand)
| Candidate | Base rate | Falsification | Published? | Final count | Verdict |
|---|---|---|---|---|---|
| A 2026 v all years since elimination | A year topping all earlier years since 2000 combined: 0 of 18, 2008-25 (max 0.54, 2014); 2026 = 1.36 | 9,210 v 6,774 | Close variant published (18 months v 25 years) | Only strengthens | KEEP |
| B 2026 v an average pre-vaccine year | 1953-62 mean 530,216; lowest year 406,162 | 1.7%; 1.7-1.8% on three baselines | Figures public, pairing not found | 11,500 cases = 2.2% | KEEP, only with A |
| C Spread narrowed to a few states | Small totals concentrate by themselves | Not tested; file stops at 2022 | Not checked | Unknown for 2025-26 | CLOSE (context) |
| D New York 2019 | Same as C | 71.5% | Yes, CDC MMWR | n/a | KILL |

A and B merge into one finding on two scales.

## Late findings, by timing
| When | What |
|---|---|
| After the series was collected | A was not in the Phase 0 candidate list; added here, judged on the same criteria |
| Step 3 | Series verified on the Mac against the live OWID file (Steven, Dec 28); status private-only, check 5 open |
| Step 3 | "Six days" replaced by "about a week": 6.3 days now, 7.9 at 11,500 cases, 4.4-8.3 across single years 1953-62 |

## Sweep rejections (Step 3)
| Concept | Reason |
|---|---|
| 6 Ratio to all earlier years since 2000 | Carries one scale only; second scale has no place in the unit |
| 7 Share of all cases since 2000 (58%) | Same fault; a share of the total also hides the size of the total |
| 8 Rank, 47th of 89 years | Rank erases magnitude, which is the finding |
| 12 Power-of-ten zoom / log axis | Evens out the 58-to-1 gap the reader has to see |
| 18 Original's color scale, national row | Needs rates; gate G6 not collected |

## Finalists (rule: mm_2026_52_rule_step5.md)
| ID | Concept | Family |
|---|---|---|
| F1 | 17 A pre-vaccine year as 365 day-cells | Matrix (Steven) |
| F2 | 13 Full series 1938-2026, true-scale, 2000-26 magnified | Line |
| F3 | 9 Three areas on one scale | Proportional area |

## Cheap render verdicts (first renders not judged: layout faults fixed, then re-rendered)
| | C1 | C2 | C3 (gap, >= 32 px) | C4 | C5 | Result | Extra words |
|---|---|---|---|---|---|---|---|
| F1 | Pass | Pass, week drawn | Pass, 97 px | Pass | Pass | PASS | 11 |
| F2 | Pass | Pass, week in words | Pass, ~340 px | Pass; 26-year sum on a yearly axis is a misread risk | Pass after panel swap | PASS | 10 |
| F3 | Pass | Pass, week in words | FAIL, 28 px | Pass | Pass | FAIL | 3 |

| Decision | Basis |
|---|---|
| Tie-break F1 v F2 | F2 has fewer words (10 v 11); evidence unequal (F1 draws the week, F2 the history), so it does not decide |
| F3 sensitivity | The 32 px cut decides C3; F3 would win on words if it passed, but F1 alone draws the week, so the tie-break still would not decide |
| Recommendation | F1: F2's two peaks reach the same height, which repeats the misreading; chosen by Steven, Dec 28 |

## Hero decisions
| Decision | Alternative | Criterion |
|---|---|---|
| 1960s collapse left out of the image | F2 | The original heatmap already shows it (Steven) |
| Year split into two half-year bands | One 53-week band | Doubles the shared cell size, so the modern stacks gain presence without a second scale |
| 2026 stack set directly over the outlined week, neutral ink | Accent outline | Match visible; no implied timing |
| Frozen copy of the series | Live read | Live file updates weekly and would break "through December 17" |
| Numerals sized in the ratio of their totals (1.36) | 9,210 down 15% only | A size ratio of 1.9 overstated a 36% gap; guarded |
| Band gap cut 30%; unit label reworded; subtitle 14 to 15.5 pt, caption 7 to 8.5 pt | First hero | One-year reading; stacks not read as outbreak length; phone size |
| 6.34 burgundy cells fill the outlined week | Empty outline | C4 revised after an observed comprehension problem (rule file, revision block) |
| Caption: unadjusted for population growth; subtitle "So far in 2026"; OWID "with major processing by" | Earlier copy | chart-eval on the outline version: FIX FIRST, 4 fixes |

## AI cold read (formative, not reader testing; the reader had seen project context, so not fully cold)
| Checked | Result |
|---|---|
| 2026 v 26 years; about a week; partial year; burgundy not dated to the old year | All read correctly |
| "Two rows" | FAIL: 14 rows seen, in two blocks |
| What one square stands for | Inferred, not stated on the image |
| Caption, footer line | "Cut off" came from the test crop, not the chart |

## Reopened geometry: verdicts (C1-C5 as before, C6 quick scan)
| | C1 | C2 | C3 (gap) | C4 | C5 | C6 | Result |
|---|---|---|---|---|---|---|---|
| F1 filled week | Pass | Pass | Pass, 97 px | Pass (revised) | Pass | FAIL: two greys, two blocks, arbitrary week | FAIL |
| G1 bars + strip | Pass | Pass | Pass, 639 px | Pass | Pass | FAIL: burgundy at two lengths, unexplained | FAIL |
| G2 bars shrinking into strip | Pass | Pass | Pass, 639 px | Pass | Pass | Pass; wedge could read as a decline, watch | PASS |
| G3 three rows, one scale | Pass | Pass | FAIL, 14 px | Pass | FAIL: 2026 is a sliver | Pass | FAIL |

| Decision | Basis |
|---|---|
| Recommendation G2 | Only render to pass all six; Steven: build as next hero iteration, not locked |
| Thin lines over shaded taper | Compared at 413 px and full size: link still visible, text easier to read, no filled shape that could look like a falling trend |
| Grid hero archived | mm_2026_52_hero_F1_superseded.R |
| Subtitle second sentence cut; 1963 moved to the strip heading | "About a week" was said twice; the picture delivers it (Steven) |
| "about one week" set in the display face, burgundy | The discovery had less emphasis than the repeated 9,210 |

## Gates on the saved Mac PNG (3200 x 2368, G2)
| Gate | Result |
|---|---|
| Quick scan (Steven) | Pass: understood very quickly; F1 had failed it |
| Step 7.5, nine names | 9 pass; Ma watched (space right of the diagonal, kept: it carries the zoom) |
| chart-eval | SHIP; 1 minor WARN: date-bound copy, refresh data and "So far in 2026" if released after the year closes |
| Drawn to scale | Bars 1,778 and 2,418 px = 1.36, data 1.36; week segment 52 of 3,022 px |
| Locked | Geometry, typography, palette, copy (Steven, Dec 28) |
| Learning for Step 10 | One consistent unit is not the same as quick comprehension: run a quick-scan test at the cheap render, before the hero |
