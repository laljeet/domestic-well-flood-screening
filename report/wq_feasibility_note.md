# Water quality outcomes after the 2017 and 2023 floods: is an outcome analysis feasible?

Chunk 7.3, December 21, 2026. Numbers from `scripts/21_wq_feasibility.R` (outputs `wq_microbial_by_year.csv`, `wq_systems_2023.csv`).

## Answer

**Not with public federal data.** EPA's SDWIS violation records hold no health-based microbial violation for any public water system in Kern, Kings or Tulare counties from January to June 2023, and only 2 in all of 2023. 2017 has 8 (January to June), too few to test anything: 2 of the 34 systems flagged by observed 2017 water had one, against 6 of 622 unflagged systems (odds ratio 6.4, p = 0.06). An outcome analysis needs sample-level results, which exist but are not in the federal record.

## What was checked

| Data | Source | What it shows here | Usable for outcomes? |
|---|---|---|---|
| Health-based microbial violations (Total Coliform Rule, Revised Total Coliform Rule; coliform and E. coli) | EPA SDWIS via Envirofacts, 9,295 violations for the three counties | 173 from 2013 to 2025; 0 in January to June 2023 | No: too few, and see below |
| Tier 1 (acute) public notices | Same records, `public_notification_tier` | 0 in January to June 2023; 8 in 2017 | No: the closest federal proxy for a boil water notice, and just as sparse |
| Boil water notices | No public, statewide, machine-readable record found | | Only with a request (see below) |

Why the federal record is quiet: under the Revised Total Coliform Rule (in force since April 2016), a positive total coliform sample is no longer a violation; it triggers an assessment. Only E. coli MCL exceedances and missed assessments or corrective actions become violations. Flood-related contamination that a system found and fixed leaves no violation. The jump in 2016 and the drop after it in `wq_microbial_by_year.csv` is that change.

## What would make it feasible

1. **Sample-level bacteriological results for public water systems** (total coliform and E. coli, positive and negative, with dates). The State Water Board's Division of Drinking Water holds these; they may be reachable through its public Drinking Water Watch pages or a data request. With them, compare positive rates in the months after the 2023 floods for systems with observed water near their wells (`outputs/systems_with_exposed_wells.csv`, 71 systems) against the rest and against earlier years.
2. **Boil water notices and emergency notifications** from DDW district offices and county environmental health (Kern, Kings, Tulare) for January to June 2023.
3. **Domestic wells and state small systems**, which SDWIS does not cover: results from county or nonprofit well-testing efforts after the 2023 floods, if any can be obtained, matched to the sections in `outputs/priority_sections.csv`.

## Recommendation

Ask DDW for 2022 to 2023 bacteriological sample results for the 656 community and non-community systems in the three counties, and ask the three county environmental health departments for 2023 notices and well-testing records. If the sample results arrive, the comparison above is a short analysis; without them, report exposure only and do not claim outcomes.
