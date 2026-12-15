# The Price of Getting Home

Is it harder to fly home to Puerto Rico than it was in the early 2010s?

**Read the story:** <https://price-of-getting-home.netlify.app> · **Evidence and methods:** <https://price-of-getting-home.netlify.app/evidence/> · **Code:** <https://github.com/poncest/price-of-getting-home-story>

> **Two repositories.** The analysis was developed in a private working repository that also holds decision records and fare statistics that were not cleared for publication. This repository is the public release: built from the private repository by an allowlist-and-audit script into a single fresh commit, with no history. See `docs/PUBLIC_RELEASE.md`.

A data story about flights between the US mainland and Puerto Rico, 2010–2025, built from federal flight records: the typical fare paid (the DB1B ticket survey), the seats airlines scheduled (T-100) and how those seats were spread across the year.
- Four questions and their outcome rules were fixed before the two periods were compared.
- Three supplementary checks followed in a separate frozen plan.
- Every number on the page is computed in R and exported to a small data contract; the page code only formats and places it.

> These are market aggregates. They do not measure affordability, what any one traveller paid, or whether a seat was available on a given date.

## The story in four findings

| | Finding | Formal outcome |
|---|---|---|
| 1 | After inflation, the typical fare paid fell 25% island-wide ($249 → $186), and it was lower at each airport, through mid-2025. *Supplementary check:* on 58 of 59 routes flown in both periods, the fare was lower | H1 not supported. H0 price supported at each airport; limited support island-wide |
| 2 | Scheduled seats a year rose 63%, more than twice the growth rate of US domestic scheduled seats (+28%) | H2 not supported. H0 access supported |
| 3 | The busy–lean gap widened (43% → 49% of an average month), mainly in 2024–25. Every month still gained seats island-wide, and the typical fare was lower in every season | H3 supported (island-wide, SJU). H0 timing not supported |
| 4 | All three airports shared in the gains on price and seats; Ponce had fewer seats in September and October than in the early 2010s | H4 not supported |

H0 states that getting home *has not* become materially harder. "Supported" means the measured change was small or favoured travellers; it is not a statistical equivalence claim. All outcomes are descriptive classifications fixed in advance, not significance tests. The preregistration is not fully data-blind: an earlier data-quality review had been seen before some cut-offs were set (`docs/METHODS.md`).

## Three levels of reproducibility

| Level | What it shows | Needs | Commands |
|---|---|---|---|
| **1 · Publication** | The published pages and their data contract are exactly what is in `site/`, and every published value is on the cleared list | Node 20+ | `npm ci` · `npm run check` · `npm run serve` |
| **2 · Code verification** | The disclosure checks and the pages behave as claimed: every on-page number equals the data contract; no uncleared value; layout, keyboard and automated accessibility checks | Node 20+, a Playwright Chromium; R 4.3+ with testthat for the R suites | `npm run test:check` (43) · `npx playwright install chromium` · `npm run test:site` (24) · `npm run audit:a11y` · R test suites (synthetic fixtures, no data needed), from the repository root: `Rscript tests/<phase>/run_*.R` |
| **3 · Full analytical reproduction** | The analysis from raw public files: validation (Phase 0), analytical datasets (Phase 1), preregistered assessments (Phase 2), supplementary checks, and the exports in `site/data/` | R 4.3+, about 6 GB of disk, files downloaded from BTS and BLS yourself | `DATA_SOURCES.md`, then the scripts in `R/` in numbered order |

**Level 2 notes.**
- The automated accessibility tests (axe-core, WCAG 2.2 A/AA rules) and the audit script check what can be automated. They do not establish full WCAG conformance; manual keyboard and screen-reader checks were done separately.
- `tools/fares_cleared.mjs`, `tools/seats_context.mjs` and `tools/outcomes.mjs` re-derive the exports from the analysis outputs. They are included for transparency and run after a Level 3 reproduction.

**Level 3 notes.**
- A full run produces the complete set of statistics, including those the story does not publish.
- The published story shows only the statistics cleared in its disclosure review (`contract/`).
- Some steps refer to frozen decision records of the private repository (pre-specifications and gate records). Where a script checks for such a file, its header says so.
- Steps that need downloaded data stop with a message naming the missing file. (The R test suites use synthetic fixtures and belong to Level 2: they verify the code, not the analytical results.)

Packages: readr, dplyr, tidyr, purrr, jsonlite, arrow, fs, glue, testthat (see each script's header). No renv.

## Repository layout

| Path | What it is |
|---|---|
| `site/` | The story and the Evidence and methods page: static HTML/CSS/JS, D3 v7.9.2, self-hosted fonts. `site/data/` is the data contract (JSON with a checksum manifest), written by R and never edited by hand |
| `contract/` | The disclosure decision table and the list of cleared fare statistics the site may hold |
| `tools/` | `check_public.mjs` (fail-closed disclosure check), `build_public.mjs` (allowlist build), `serve_public.mjs` (local server), export verifiers |
| `tests/` | Browser, accessibility and disclosure tests (Playwright, axe-core); fail-closed check tests; R test suites with synthetic fixtures |
| `R/` | The pipeline, in numbered order. The restricted-tier export used only for a private local view is not included |
| `docs/` | `METHODS.md`, `ANALYSIS_RECORD.md` (phases, gates, outcomes, amendments and limitations, without uncleared statistics), `PUBLIC_RELEASE.md` |
| `DATA_SOURCES.md` | Sources, terms and how to download each file |

## Data

| Data | Source | In this repository |
|---|---|---|
| DB1B Market (10% ticket sample), 2010 Q1–2025 Q2 | US DOT, Bureau of Transportation Statistics | No (public; see `DATA_SOURCES.md`) |
| T-100 Domestic Segment, 2010–2025 | US DOT, Bureau of Transportation Statistics | No (public) |
| CPI-U, all items (`CUUR0000SA0`) | US Bureau of Labor Statistics | No (public domain) |

Data were retrieved on 10–11 December 2026. This is a fixed analytical record and is not updated.

## Citation

Ponce, S. (2026). *The Price of Getting Home: Flights between the US mainland and Puerto Rico, 2010–2025* [Data story]. Version 1.0.0, published 15 December 2026. https://price-of-getting-home.netlify.app/. ORCID 0000-0003-4457-1633.

## Licence

- Code: MIT (`LICENSE`).
- Original text and charts: CC BY 4.0 (`LICENSE-CONTENT.md`).
- Data: US government sources, under their own terms.

## Disclosures

Independent personal research using public government data. Not affiliated with, sponsored by or endorsed by any employer or other organisation. Developed on personal time, using personal equipment and accounts, as a noncommercial project for education and professional development.

Steven Ponce · [ORCID](https://orcid.org/0000-0003-4457-1633) · [LinkedIn](https://www.linkedin.com/in/stevenponce/) · [GitHub](https://github.com/poncest) · [Portfolio](https://stevenponce.netlify.app)
