# PGH data contract · schema v1.0.0 (Phase 4, P4-1)

"R computes, D3 draws." Every number on the page comes from these files. D3 may scale, lay out and format; it never derives estimates, changes, medians or windows.

## Tiers and isolation

| Tier | Location | Produced by | In Git | Shareable |
|---|---|---|---|---|
| Public (T-100) | `site/data/` | `R/15_phase4_export_public.R` | Yes | Only via `dist/public` after `tools/build_public.mjs` |
| Synthetic fares | `site/data/fares_synthetic.json` | same | Yes | Same |
| Restricted fares | `private/realfare/data/` | `R/16_phase4_export_restricted.R --confirm-owner-local` | **Never** | **Never** (until Phase 5 review) |

Isolation is enforced in four independent ways, not by `.gitignore` alone:
1. **Separate location.** Restricted files live under `private/`, outside `site/`. The restricted script refuses to write anywhere else, and the public writer refuses anywhere but `site/data`. The public page code contains no path to, and no switch for, restricted data. The local real-fare view is a separate harness under `private/` (P4-3).
2. **Explicit allowlist.** `tools/PUBLIC_ALLOWLIST.txt` lists every file, with no wildcards. Any file in `site/` that is not listed fails the check.
3. **Fail-closed check** (`tools/check_public.mjs`) blocks:
   - unlisted or missing files, symlinks, and forbidden names or types;
   - manifest problems: MD5 mismatches, a skipped Stage B cross-check, or `fare_mode` other than `synthetic`;
   - fare-like keys with numbers;
   - non-schematic numbers in the synthetic file;
   - references to private or restricted paths;
   - dollar amounts.
4. **Build and commit gates.** `tools/build_public.mjs` copies only allowlisted files, re-checks the copy, and only then replaces `dist/public`. The pre-commit hook (`tools/hooks/pre-commit`) blocks staged `private/`, `dist/` and restricted names, and runs the check when `site/` changes.

## Public files

| File | Content |
|---|---|
| `summary.json` | Windows; price direction (`lower`), island-wide support label (`Limited support`), `route_mix_established: false`; island-wide seats and nonstop-origin change; seasonal gap start, end and change; fare-seasonality directions; H3 labels |
| `access_windows.json` | Per unit (ISLAND-WIDE, SJU, BQN, PSE): seats, departures and nonstop origins, each with start, end and change. Windows 2010–2012 vs 2023–2025, using window medians |
| `seasonal_gap.json` | Per unit: busiest-minus-leanest share of the average month; start, end and relative change |
| `seasonality_cycle.json` | Island-wide: 12 months × {start, end}, each month's seats as a share of its year's average month |
| `fares_synthetic.json` | `synthetic: true`; schematic numbers only (110/90; line 100→82); windows; data end 2025Q2; direction |
| `manifest.json` | Schema version, input MD5s, `stage_b_crosscheck` (must be `passed`), `fare_mode: synthetic`, file MD5s |

Numbers are stored at full precision. Display rounding is a formatting rule in D3; it is not a derivation.

## Verification

- `Rscript tests/phase4/run_p4_contract_tests.R` (16 checks). These cover:
  - input MD5s;
  - frozen constants;
  - an independent recomputation (1e-12);
  - schema, manifest and disclosure scans;
  - R8;
  - the Stage B file cross-check, laptop only.
- `node --test tests/phase4/check_public.test.mjs` (16 fail-closed cases).

## Phase 5 · cleared fare tier (decision P5-W1-20261213)

| Tier | Location | Produced by | In Git | Shareable |
|---|---|---|---|---|
| Cleared fares | `site/data/fares_cleared.json` | `R/17_phase5_export_cleared.R` (run after `R/15`) | Yes | Only via `dist/public` |
| Cleared list | `contract/fares_cleared_list.json` | same | Yes | No (reference for the check) |
| Decision table | `contract/fare_disclosure_P5-W1.csv` | owner decision, PGH_10 | Yes | No |

- **Values are rounded at export.** C1 and C2 are in whole dollars; C4 levels in one-decimal percent; changes in whole percent, computed before rounding. No full-precision fare value enters the public tier.
- **Blocks:** `c1` (window medians and change, four units), `c2` (island-wide quarterly, 2010Q1–2025Q2), `c4` (MRSD values at island-wide and SJU; direction only at BQN and PSE). C3, C5 and DB1C never appear.
- **Manifest** fields: `fare_mode: "cleared"`; `fare_disclosure` holds the decision ID, the cleared-list path and its MD5, and the generator. `fares_synthetic.json` is archived to `design/phase4_archive/`.
- **Check:** `tools/check_public.mjs` requires the site file to equal the cleared list exactly. `tools/build_public.mjs` requires cleared mode from the R export.
- **Independent verification:** `node tools/fares_cleared.mjs` re-derives the values from the frozen sources with separate code.
- **Release audit:** `node tools/audit_release.mjs` covers public assets, tracked source and Git history.
- **Tests:** `node --test tests/phase5/check_cleared.test.mjs` (15 cases).

## Phase 5 · addendum 2 additions (PGH_12)

| Tier | Location | Produced by | Content |
|---|---|---|---|
| Cleared fares, block `c6` | `site/data/fares_cleared.json` | `R/17_phase5_export_cleared.R` (independent: `tools/fares_cleared.mjs`) | C6 (disclosure record §5b): routes compared, lower, higher and unchanged, plus passenger coverage as a whole percent per window; island-wide and SJU only. No change, band or route identifier |
| Public T-100 context | `site/data/seats_context.json` | `R/19_phase5_export_context.R`, run after R/17 (independent: `tools/seats_context.mjs`) | DX3 benchmark (Puerto Rico vs US domestic seats and amplitude); DX2b island-wide months and group medians; airport months with fewer seats than in 2010–12 |

`check_public` enforces the C6 key set and whole numbers, and requires `seats_context.json` to come from R/19 (preview files are refused by `build_public`).

## Phase 5 · addendum 3 addition (PGH_12)

| Tier | Location | Produced by | Content |
|---|---|---|---|
| Public formal outcomes | `site/data/outcomes.json` | `R/20_phase5_export_outcomes.R`, run after R/19 (independent: `tools/outcomes.mjs`) | 26 frozen Phase 2 outcome labels; H0-price cut-off sets (labels and set counts only). `check_public` refuses any value, change, band, median, link or ratio key |
