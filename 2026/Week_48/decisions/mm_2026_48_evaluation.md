# MM 2026 W48 — evaluation

Numbers: `mm_2026_48_decision_record.R` (all guards pass on Steven's Mac, sections 1-7 + F10).
Narrative, reasoning and lessons: the archive diary entry.

## Evidence Scorecard (Step 2)

| Candidate | Claim | Verdict | Deciding evidence |
|---|---|---|---|
| A | Everest deaths rose, the crude fatality ratio fell (2.01% -> 0.82%, expedition totals) | Context | Published: Dodge et al. 2026, J Physiol (1.4% -> 0.7%) |
| B | Hired staff die of objective hazards, members of falls / exhaustion / exposure / AMS (65.8% vs 14.5%, Everest) | Context | Published: Largent, BMJ 2014, Table 1 (52/77 vs 23/157) |
| C | Busy peaks got safer, hard peaks did not | Killed for this week | Not recomputed on expedition totals; ~10 deaths per peak-decade; leaves the Everest frame |
| D | Individual records inflate hired staff's death ratio 1.25-6.1x versus members | **Lead** | Survives every falsification row below; misreading published (climbing-history.org report; Gruman 2020) |

## Candidate D falsification (decision record sections 5-7)

| Test | Result | Consequence |
|---|---|---|
| Identity R_records = R_totals x C_member / C_hired | Holds exactly; mutation test fails as it should | Coverage and convergence are one finding |
| Member record-to-total ratio | 0.957-0.998 | Effect predominantly in the hired denominator |
| Leave Everest out | Multiplier >= 1.18; reversal 2 of 5 decades | Reversal never claimed universally |
| Drop 1996, 2014, 2015 | Multiplier >= 1.25; reversal 4 of 5 | Same |
| Drop each decade's top hired-death expedition | Multiplier >= 1.25; reversal 4 of 5 | Same |
| F10: drop 104 count-inconsistent expeditions | Multiplier 6.47 -> 1.25; reversal 5 of 5 | Inconsistencies do not drive the finding |
| Denominator integrity (76 / 50 / 12; 6 Everest hired deaths below 5,300 m) | Totals imperfect | "Alternative" denominator, never "corrected" |
| Exposure | Neither denominator counts trips, time at altitude or duties | Copy: "Neither calculation establishes which group faces greater underlying risk" |
| Novelty | HBN 2021 Chart D-35 uses above-base-camp denominators; no records-version comparison found (per review; not verified here) | Provisional pass; never claim "first" |
| Period | 1950s / 1960s hold 9 and 10 hired deaths | Series starts 1970s; effect holds earlier too |

## Concept sweep (Step 3): rejection gate

| Concept | Rejected because |
|---|---|
| Deaths as dots | Encodes the invariant |
| Expedition scatter | 126 expeditions break rows <= total |
| Peak-group small multiples | Reversal fails outside Everest; invites comparisons the data can't carry |
| Log decomposition | Asks the reader to add logarithms |
| Reader toggle | Static PNG medium (parked) |
| Unit grid, iceberg, flow | C6: imply person-level containment or movement between tables |
| Endpoint slope | Drops three of five decades |
| Mirror | First killed (two populations), revived as the two-record ledger: the reason killed a framing, not the concept |

Mirror tally (last 10 TT + MM heroes): bars 3, dot strip 3, table 2, units 1, line 1; bars 3 of the last 4 -> escalation (wild card rendered; bars carry the burden of proof).

## Cheap renders (Step 5)

Rule declared before any render: C1 mechanism, C2 invariant numerator, C3 no risk ranking, C4 bounded reversal, C5 denominator named, C6 population fidelity; pass/fail; two or more pass -> tie-break 1 Steven's first read, tie-break 2 fewest marks.

| Render | C1 | C2 | C3 | C4 | C5 | C6 | Eligible |
|---|---|---|---|---|---|---|---|
| F1 paired denominator bars | PASS | PASS | PASS | shared | PASS | PASS (watch: subset reading) | yes |
| F2 log-axis ratio dots | PASS* | PASS | watch | shared | PASS | PASS | yes |
| F3 two-record ledger | PASS | PASS | PASS | shared | PASS | PASS | yes |

\*Logged FAIL first ("no mark encodes a denominator"), corrected before Steven's read: the declared wording was "legible without the caption" and the subtitle is common to all three, so an undeclared stricter test could not decide a loss. C4: scope sat in the caption in all three (cannot decide; fixed at build).
Scaffold defects fixed once across all three before any verdict: decade order (F1), member comparator wording, legend placement (F2).
**Tie-break 1: Steven's first read, "i am more inclined towards the data table" -> F3.**

## Hero gates (Steps 7.5 and 8), on Steven's saved file (3200 x 2240, 320 dpi)

| Gate | Result |
|---|---|
| Step 7.5 | Kanso, Yugen, Shibumi, Fukinsei, Seijaku, Shizen, Datsuzoku, Ma: PASS. Jo-ha-kyu: WARN, accepted by Steven as a design decision: the subtitle states the finding before the table (comprehension over discovery) |
| Step 8 chart-eval | SHIP; Technical Hygiene WARN closed by decision record section 8 run on the Mac |
| Contrast on #F5F3EE | ink 13.2:1; records #722F37 8.7:1; totals #655C55 5.9:1; muted #72685F 4.9:1 |

## Copy decisions

| Decision | Alternatives | Verdict | Evidence |
|---|---|---|---|
| Headline | "Count only the hired workers... six times as likely" / "Who gets counted changes the picture..." / "The same deaths tell two different stories..." | Third | First was ambiguous (5.87x vs 6.11x; "as whom?"); third passes the 5-second test |
| Subtitle gap figures | "several times higher" | "about six times as high in the 1970s, about 25% higher by the 2010s" | Gap 6.37x -> 1.25x (section 8a) |
| Limitation line | "everyone who went above base camp, in both groups" | "all expedition members, and the hired staff who went above base camp" | TT dictionary: only hired_staff is restricted to above base camp |
| Hired staff gloss | "mostly high-altitude workers" | "such as high-altitude workers" | 92.5% describes the selectively recorded staff, not the workforce |
| Dot tracks | with / without | Without | Kanso: the % already carry the value |
