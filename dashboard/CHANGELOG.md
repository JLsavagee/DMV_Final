# Dashboard change log and paper alignment

Working file: `Output/Dashboard_Final/Olist Production.twbx` (backups of every step in `Output/Dashboard_Final/backup/`).
GitHub main still has the 17 Dec version (PR #4). None of the 18 Dec changes are pushed.

Status key: **Aligned** = paper already matches. **Gap** = paper says nothing yet, a sentence would help. **Mismatch** = paper or Figure 3 now says something different.

## 17 Dec (merged as PR #4)

| # | Change | Paper | Status |
|---|---|---|---|
| 1 | Grey for other sellers, orange for priority, dark orange for "Both", teal for selected | 2.3, 5.4 | Aligned |
| 2 | Question title, three key figures, scorecard strips | 2.2, 5.3 | Aligned |
| 3 | Order counts (n) under quarterly values | 2.2, 5.5 | Aligned |

## 18 Dec

| # | Change | Paper | Status |
|---|---|---|---|
| 4 | "Last Orders" tag removed from table and scorecard | Not mentioned | Aligned |
| 5 | Panel titles rewritten as a story (situation, problem, what to do); later reworded by Noah to "Vendors ..." titles | 5.3 opens with "How many sellers need review?" | Aligned on structure. **Mismatch** on wording: dashboard says "vendors", paper says "sellers" (2.2 also quotes the title as "which sellers Olist should review first") |
| 6 | KPI sub-lines: "Each has 30 or more scored orders." / "That is 17.6% of the eligible sellers." / "Item sales without freight. Not a loss estimate." | 4.2, 5.3, 6.1 | Aligned. Conclusion (8) must not call R$2.70 million "revenue at risk" |
| 7 | Columns swapped: scatterplot and table left, scorecard and quarterly chart right (follows the top-left zigzag, Knaflic) | 5.3: "We placed the scorecard to the left of the scatterplot and seller table" | **Mismatch**: change "left" to "right". Figure 3 shows the old layout |
| 8 | Scorecard header as sentences: "S0191, SP. Late only." / "Priority. R$138,968 in sales. 161 of 884 late." | 5.1, 5.4 ("states the reason in words") | Aligned |
| 9 | Rank on each strip: "Later than 83% of sellers", "Rated lower than 74%", "Higher than 78%" (share of the 618 eligible sellers, no weights) | Not mentioned | **Gap**: one sentence in 5.2 on what the ranks are and why there is no combined score |
| 10 | Quarter labels "Q1 17 ... Q2, Jul–Aug", sorted by real quarter; line under each shows n instead of the cut-off value; footnote now "n = orders behind each value." | 2.2, 5.5 ("observation counts for context"), 7.3 | Aligned |
| 11 | Rule line moved under the legend, uses legend words: "Priority: sales of at least R$8,154 and over 10% late or rated below 3.8. Both: both limits broken." Small grey, right-aligned. Scatterplot took the freed space | 2.3, 5.4 | Aligned |
| 12 | Panels as cards: rounded corners (10 px), about 12 px gaps, slightly darker page background (#e6ecf3), contents scaled to fit | 5.4 (enclosure groups the scorecard) | Aligned. Rounded corners are styling only: no reading supports them, do not cite theory for them |
| 13 | ~~Parameter boxes with rounded borders~~ (removed again in #15) | Not mentioned | n/a |
| 14 | Saved click on the rule line cleared (it showed as a blue band) | n/a | n/a |
| 15 | Borders and rounded corners removed from the seven parameter boxes (Noah: they did not fit). Cards keep their rounded corners | Not mentioned | Aligned |
| 16 | Main title 19 pt to 24 pt; subtitle moved under it | 2.2 quotes the title | Aligned on size. Wording mismatch from #5 still open (vendors) |
| 17 | Parameters condensed and right-aligned, shorter labels: "State", "Min. sales (R$)", "Late above (%)", "Rating below" (parameter names inside the workbook unchanged) | 5.2 and 5.5 describe cutoffs in words, not by label | Aligned. Figure 3 shows the old labels |
| 18 | Legend and rule merged into one horizontal line under the chart title, each part in its own colour: "● Priority: sales ≥ R$8,154 and over 10% late or rated below 3.8" (orange), "● Both: both limits broken" (dark orange), "● Other" (grey), "● Selected" (teal). Cutoffs still update with the parameters. Old legend boxes removed | 2.3 and 5.4 (same colour, same meaning; reason in words, not colour alone) | Aligned |
| 19 | Scorecard's navy header stretched to the card's edges, top corners rounded to match the card (no light strip or square corners inside the rounded card) | n/a | n/a |
| 20 | "Both" colour darkened from #7a2408 to #4f1503 (scatterplot dots, table label, legend text). Priority orange #c64b16 kept for text contrast on white (4.75:1). Colour difference Priority vs Both up from 18.6 to 29.3 (OKLab x100); red-blind 16.6 to 25.2, green-blind 18.8 to 29.5 | 2.3 and 5.4 (darker shade of the same colour for the most urgent cases) | Aligned |

## Open before submission

- A saved click highlights the "Total Sales" figure in light blue. Click an empty spot before the final save (or ask me to clear it) so it does not show on Tableau Public.

- At 12:48 Tableau saved once more while closing (file went from 269,084 to 268,982 bytes) and that save was replaced by change #15. Anything done in Tableau in that last minute may be missing. Tableau's autosave copy is `Output/Dashboard_Final/.~Olist Production__68272.twbr`.
- Saved state at 13:02: Min. sales 8,154.24, selected seller S1527. Keep it that way for the final save.

- Figure 3's caption says S1527 is selected.
- Re-export Figure 3 from the final workbook (layout changed in #7, text in #5, #8-#11).
- Decide "sellers" or "vendors" for both dashboard and paper (#5).
- "Is This a Lasting Issue?" now wraps onto two lines in its narrower box. Shorten or accept.
- The grey outline around "What to Do" is not in the zone's style; check in Tableau whether it is a border or only the selection outline.
- Push the final workbook to GitHub and publish it to Tableau Public; the local branch `final-figures-and-dashboard` only holds change #4 and `extra_checks.R`.
