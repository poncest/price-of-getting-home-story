# DATA_SOURCES

Licensing, attribution and redistribution for every PGH data source.
**Terms reviewed:** 2026-12-10. **Status:** CPI equivalence verified 2026-12-10 (`decisions/2026-12-10_cpi_source_bls.md`). Approved by the owner as revised, 2026-12-10; eligibility check 7 closed.

## Bureau of Transportation Statistics (BTS)

| Dataset | Used for | Terms |
|---|---|---|
| Airline Origin and Destination Survey, DB1B Market (10% sample) | Historical fares, 2010 to Q2 2025 | Domestic O&D data unrestricted (see note) |
| DB1C Market ("Data Bank 1C PUBLIC MARKET version") | Fares from July 2025 | Domestic O&D data unrestricted (see note) |
| T-100 Domestic Segment (All Carriers) | Airport discovery, passengers, seats, departures | Publicly available under 14 CFR §291.45(f) (see note) |

**Note on O&D data.** BTS's restricted-data page classifies domestic Passenger Origin-Destination Survey data as unrestricted, and domestic-to-international data as permanently restricted. The page does not name DB1B or DB1C. PGH's reading: both are the public release of the domestic O&D survey, and mainland-to-Puerto Rico flights are domestic. Flights to Puerto Rico from foreign airports are out of scope (`_PLAN.md` §2), so no restricted international data are used. The T-100 international restriction (six months from the data date) likewise does not apply.

**Sample rates.** DB1B is a 10% ticket sample, collected quarterly, for travel before July 2025; DB1C is a 40% sample, collected monthly, from July 2025 (BTS O&D Survey Data and OD-40 pages). PGH's nominal passenger expansion factors are therefore 10 (DB1B) and 2.5 (DB1C).

**Note on T-100.** 14 CFR §291.45(f) makes domestic on-flight market and nonstop segment data publicly available after processing (military data excepted), and defines domestic operations to include those to or from Puerto Rico. The data.gov CC0 1.0 entry describes a different product (an annual combined T-100 dataset in the National Transportation Atlas Database), not the monthly TranStats files PGH uses, so it is kept as background only.

**Attribution:** U.S. Department of Transportation, Bureau of Transportation Statistics.

References:
- https://www.bts.gov/topics/airlines-and-airports/restricted-data
- https://www.bts.gov/topics/airlines-and-airports/origin-and-destination-survey-data
- https://www.bts.gov/OD-40
- https://www.law.cornell.edu/cfr/text/14/291.45
- https://catalog.data.gov/dataset/t-100-domestic-market-and-segment-data (annual NTAD product; background only)

## Bureau of Labor Statistics (BLS)

| Series | Definition | Used for |
|---|---|---|
| `CUUR0000SA0` | CPI-U, all items, U.S. city average, not seasonally adjusted, monthly | Deflator, constant 2024 dollars |

BLS publications are in the public domain and may be used without permission; BLS asks to be cited as the source. The BLS emblem is a registered trademark and is not used in PGH.

October 2025 CPI was not published (no data collection during the federal shutdown). PGH interpolates that month and flags it (`R/functions/cpi.R`).

**Acquisition:** direct from the BLS flat file `https://download.bls.gov/pub/time.series/cu/cu.data.1.AllItems` (script 0A-5 onward). BLS reserves the right to block automated retrieval programs that lack owner contact information, and prohibits excessive automated requests. PGH sends an identifying User-Agent with a contact address read from the `PGH_BLS_CONTACT` environment variable (not stored in the repository), and downloads one file per run.

**Attribution:** U.S. Bureau of Labor Statistics, Consumer Price Index.

References:
- https://www.bls.gov/opub/copyright-information.htm
- https://www.bls.gov/bls/blsterms.htm
- https://www.bls.gov/cpi/factsheets/cpi-series-ids.htm
- https://data.bls.gov/timeseries/CUUR0000SA0

## FRED (Phase 0A only, retired 2026-12-10)

Phase 0A (script 0A-4) acquired the same series as FRED `CPIAUCNS`. The series is public domain at source, but FRED's own terms add restrictions:

- No use of FRED services or content in connection with developing or training software programs or systems, machine learning or generative AI.
- No storing, caching or archiving FRED content.

Script 0A-4 saved one dated FRED file locally (`data/raw/cpi/`, gitignored, never redistributed). From script 0A-5, CPI comes directly from BLS, the producer. The equivalence check (`R/00_phase0a_cpi_equivalence.R`) passed on 2026-12-10 and the FRED file was deleted. Only the pass/fail summary is retained; no FRED values.

References:
- https://fred.stlouisfed.org/series/CPIAUCNS
- https://fred.stlouisfed.org/legal/

## Redistribution policy

| Material | In the public repository? |
|---|---|
| Raw BTS and BLS downloads | No |
| Intermediate files (e.g. Parquet caches) | No |
| Aggregated analytical datasets | Yes |
| D3 JSON data | Yes |
| Acquisition and processing scripts | Yes |
| Source URLs and retrieval manifest | Yes |
| Decision records and verification summaries | Yes |
| Private administrative records | No |

Not publishing raw data is a project choice (repository size and clarity), not a licensing requirement; the scripts and manifest make every output reproducible from source. The project's own code license does not extend to third-party data and implies no endorsement by any source agency.

## Disclaimer (for README and site)

> This is an independent personal project based on publicly available data. The views expressed are my own and do not represent those of any employer. Not affiliated with or endorsed by BTS, BLS or the Federal Reserve Bank of St. Louis.
