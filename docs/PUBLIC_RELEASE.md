# Public release

**Decision (owner, 14 December 2026):** publish the story, its data contract, the verification tests and the analytical pipeline (scope P2). Keep the decision records, data, outputs, design renders, the restricted real-fare view and the Git history private.

## Two repositories

| | Private working repository | Public release (this repository) |
|---|---|---|
| Purpose | Full analysis, decision records, restricted evidence | The story, data contract, verification, pipeline code, curated record |
| Git history | Full (contains statistics that were not cleared) | One fresh commit, no history |
| Visibility | Always private | Public |

**Why a separate repository.** A read-only history audit of the private repository (12 December 2026) found statistics that were not cleared in its decision records and history. Deleting files does not remove them from earlier commits, so the private repository is never made public.

## How this repository is built

`tools/make_public_release.mjs` (kept in the private repository):
- copies an explicit allowlist only;
- applies a small set of documented text transforms (below);
- writes a SHA-256 manifest (`docs/PUBLIC_RELEASE_MANIFEST.txt`);
- runs a fail-closed audit;
- with `--git`, creates a single commit.

## Audit (any failure stops the build)

| # | Check |
|---|---|
| A1 | Every file is on the allowlist; nothing else; no symlinks |
| A2 | No forbidden paths or types (data, outputs, decision records, design renders, the real-fare view, build output; `.rds`, `.parquet`, `.zip`; CSV only for the disclosure decision table) |
| A3 | The disclosure check passes on `site/`. File counts reconcile: the site allowlist, `site/` and the data manifest |
| A4 | Restricted-value canary scan: every uncleared fare statistic from the private outputs, in its plausible renderings, is searched for in every text file. A hit fails unless it is a documented, verified coincidence (below) |
| A5 | Every dollar amount in any text file is a cleared value |
| A6 | No identity or policy material: organisation names unrelated to the data sources, compliance or project-screening records, personal e-mail addresses, links to the private repository |
| A7 | No secrets (tokens, keys, environment files) |
| A8 | No images other than the fonts and the social preview; nothing from the real-fare view |
| A9 | Placeholders: none left in a final build |

## Text transforms applied to the public copy

| File | Change | Why |
|---|---|---|
| `R/00_phase0a_spike.R` | Eligibility wording in comments and the printed report replaced with neutral "separate project authorization checks" | Project-screening details stay private (owner decision); no code logic changes |
| `R/functions/s11.R` | The AC01 criterion text and its disclosure note made neutral | Same |

`R/00` is kept because the Phase 0A tests run it and other tests read code and constants from it.

## Excluded on purpose

| Item | Why |
|---|---|
| `R/16_phase4_export_restricted.R`, `tests/phase4/run_p4_contract_tests.R` | They write or read the restricted real-fare tier used only for a private local view |
| Test result logs (`tests/**/last_*.csv`) | Logs from local runs |

## Canary scan: what it looks for

The canary list holds every uncleared fare statistic from the private outputs, in the forms a leak would plausibly take:
- the full-precision value;
- 3 or 4 decimals with at least four significant digits;
- one-decimal percentages written with "%";
- fare levels with 1 or 2 decimals, and as whole dollars.

Shorter forms (for example "1.25") are not used, because they collide with ordinary numbers such as CSS sizes. Dollar amounts are checked separately (A5).

Two files are not scanned, and their SHA-256 is recorded in the manifest:
- the third-party D3 library;
- `package-lock.json`.

## Verified coincidences in the canary scan

Each match below was checked: the token does not occur as an exact value anywhere in the private decision records, datasets or outputs. Exceptions are tied to one file and one token; an exception that stops matching is reported so it can be removed.

| Check | File | Token | Reason |
|---|---|---|---|
| A4 | `tools/serve_public.mjs` | `127.0` | Part of the loopback address 127.0.0.1 (local test server), not a statistic. |
| A4 | `tests/phase5/a11y_audit.mjs` | `127.0` | Part of the loopback address 127.0.0.1 (local test server), not a statistic. |
| A4 | `tests/phase5/site.test.mjs` | `127.0` | Part of the loopback address 127.0.0.1 (local test server), not a statistic. |
| A4 | `tests/phase0b/run_s11_tests.R` | `324.2` | Synthetic fixture in a block headed 'fake outputs (values are synthetic)'. |
| A4 | `tests/phase0b/run_s11_tests.R` | `287.65` | Synthetic fixture in a block headed 'fake outputs (values are synthetic)'. |
| A4 | `tests/phase0b/run_s11_tests.R` | `255.13` | Synthetic fixture in a block headed 'fake outputs (values are synthetic)'. |
| A4 | `tests/phase0b/run_s11_tests.R` | `271.66` | Synthetic fixture in a block headed 'fake outputs (values are synthetic)'. |
| A4 | `tests/phase0b/run_s5_tests.R` | `300.0` | Synthetic CPI fixture value written by the S5 test. |
| A4 | `tests/phase0b/run_s8_tests.R` | `1.0001` | Synthetic boundary value for the outlier-fence test (1 inside; 1.0001 and 0.9999 outside). |
| A4 | `tests/phase4/check_public.test.mjs` | `215.4` | Planted synthetic value that the fail-closed test expects check_public to reject. |
| A4 | `tests/phase4/check_public.test.mjs` | `$215` | Planted synthetic dollar amount that the fail-closed test expects check_public to reject. |
| A5 | `tests/phase4/check_public.test.mjs` | `$215` | Same planted test string; the test asserts that a dollar amount in HTML fails the public check. |
