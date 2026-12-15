# Analysis record

A condensed record of how the analysis was built and reviewed. The full decision records stay in the private working repository, because they contain statistics that were not cleared for publication. This record keeps the decisions, gates, outcomes and limitations, without those statistics.

## Timeline

| Phase | Dates (2026) | Gate and outcome |
|---|---|---|
| Plan | 10–11 Dec | Plan v1.0 approved. Project checks completed before full data acquisition |
| 0A · Feasibility spike | 10–11 Dec | Technical GO to full validation. CPI taken directly from BLS after an equivalence check against FRED |
| 0B · Full validation | 11 Dec | **CONDITIONAL GO.** Completeness and integrity checks; coverage; fare-floor and CPI-interpolation sensitivity (not material); outlier screening; tails review. The 2025 survey break was examined and comparability was **not established**, so fare conclusions are limited to 2010 Q1–2025 Q2 and no continuous cross-era fare series is built |
| 1 · Analytical datasets | 11–12 Dec | **PASS with limitations carried forward.** Two independent builds reproduced each other exactly |
| 2 · Preregistered assessments | 12 Dec | Preregistration frozen (revision 4), then run in two stages. **CONDITIONAL PASS**: findings accepted with qualifications. A reporting gap was closed by read-only extraction |
| 3 · Narrative and design | 12–13 Dec | Story specification v1.0 frozen. The formal comprehension test was not met: the reader responses were AI-assisted, which was recorded as an owner exception; formative feedback only |
| 4 · Production | 13–14 Dec | Static D3 story, public-build allowlist, fail-closed disclosure check, browser tests. Closed 14 Dec after a local check of the restricted real-fare view |
| 5 · Disclosure, diagnostics and editorial | 13–14 Dec | Fare disclosure review (cleared list). Diagnostic extension: three supplementary checks, pre-specified and frozen, two-session cap. Narrative architecture revised (the turn moved from timing to the same-route evidence). Publication structure. Accessibility verification. Copy lock |
| 6 · Public release | 14 Dec | This repository: allowlist build, fail-closed audit, independent verification |

## Amendments and owner exceptions (summary)

- **Data acquisition.** A completeness rule was amended after inspecting real data (gaps classified by carrier reporting activity) before any re-download.
- **Phase 1.** A corrective amendment added row metadata and separate reproducibility evidence before the final builds.
- **Phase 1 gate addendum.** A count of airport-months with performed departures above scheduled was corrected.
- **Comprehension test.** Not met; recorded as an owner exception.
- **Diagnostic extension.** Added after an external review questioned the analytical contribution. "No additional findings" was accepted in advance as a valid outcome.
- **Timing verdict.** "Harder, on this measure" was withdrawn after the diagnostics. The verdict became "No clear evidence of greater difficulty", with every preregistered outcome unchanged.

## Known limitations

- Fares end in mid-2025 (survey change).
- The island-wide H0 price outcome is cut-off sensitive (`METHODS.md` §5).
- Smaller airports (BQN, PSE) have fewer observations; at Ponce the fare evidence is the observed median only.
- The seasonal widening rests mainly on 2024–25.
- These are market aggregates: not affordability, individual fares, seat availability or causes.
