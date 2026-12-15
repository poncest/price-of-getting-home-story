# Methods

The same content as the Evidence and methods page (<https://price-of-getting-home.netlify.app/evidence/>), in plain text for the repository.

## 1. Data and definitions

- **Fares.** US DOT Airline Origin and Destination Survey (DB1B), a 10% sample of tickets, 2010 Q1 to 2025 Q2.
  - The measure is the passenger-weighted median fare paid on mainland-to-Puerto Rico tickets, inflation-adjusted to 2024 dollars; taxes included, optional bag and seat fees excluded; quarterly.
  - Fares under 25 US dollars (nominal) are excluded.
  - From July 2025 the survey changed (DB1C). Comparability with the earlier series could not be established, so those fares are not compared with earlier ones and are not reported.
- **Scheduled seats and service.** BTS T-100 Domestic Segment, scheduled passenger service (class F), monthly, 2010–2025: scheduled seats, departures performed, and the number of mainland airports with nonstop service. Airports were found from the data, not listed in advance: San Juan (SJU), Aguadilla (BQN), Ponce (PSE). Island-wide combines the three.
- **Inflation.** BLS CPI-U, all items, US city average (`CUUR0000SA0`), to 2024 dollars. October 2025 was not published; it is interpolated and flagged.
- **Seasonal measures.**
  - Seats: the gap between the busiest and leanest months, each as a share of that year's average month.
  - Fares: the median relative seasonal deviation, the typical distance of a quarter's median fare from its annual level. It barely registers a change confined to one quarter.
- **Data vintage.** Files retrieved 10–11 December 2026 and registered with checksums before analysis. Fixed boundaries: fares to 2025 Q2; seats to 2025.

## 2. Preregistration

Frozen on 12 December 2026, before any comparison between the two periods was computed:
- the four questions (H1–H4) and the overall question (H0);
- the measures and windows: fares 2010 Q1–2012 Q4 against 2022 Q3–2025 Q2; seats 2010–2012 against 2023–2025; window medians; 2020–21 in neither window;
- owner-defined size bands: fares and capacity under 5% / 5–10% / 10% or more; seasonal measures under 10% / 10–20% / 20% or more;
- the outcome rules: supported, limited support, not supported, insufficient evidence. These are descriptive classifications, not significance or equivalence tests.

**Not fully data-blind.** An earlier data-quality review had reported some extremes of the fixed-route diagnostics before certain cut-offs were set. No comparison between the two periods had been computed. The story and this repository state the same position.

## 3. Formal outcomes

See `site/data/outcomes.json` (labels only) or the Evidence page, §3. H0 is assessed per dimension (price, access, timing) and unit, never as one score.

## 4. Supplementary checks

Specified after an outside review in a separate plan, frozen on 13 December 2026, and run once. They can qualify how a result is described; they changed no preregistered outcome.
1. **Same routes in both periods.** Published as counts and coverage only, island-wide and at SJU: 58 of 59 and 52 of 53 routes lower. Those routes carried 94% and 93% (island-wide) of the sampled passengers flying from the mainland to Puerto Rico in the two windows. No route is named and no route-level or passenger-weighted change is published.
2. **US domestic benchmark.** Flights within the 50 states and DC, with Puerto Rico and the territories excluded. Same years, service definition and measures.
3. **Month by month, and persistence.**
   - Every month gained scheduled seats island-wide, and the typical fare was lower in every season (island-wide and SJU).
   - The widening of the seat calendar rests mainly on 2024–25.
   - Fares were more uneven between seasons in each of 2022–24; the size of that increase is uncertain.

## 5. Robustness and sensitivity

The H0 price outcome was recomputed under nine preregistered cut-off sets.
- **Island-wide:** limited support under 8 of 9. The ninth, the strictest usability cut-off, leaves too few route comparisons for the fixed-route rule to apply, and gives supported. The rules never raise an outcome on a sensitive result, so the island-wide outcome stays at limited support.
- **Each airport:** supported under all nine.

## 6. Disclosure

Fare statistics are published only at the level cleared in a documented review (`contract/`):
- window medians and changes for the four units;
- the island-wide quarterly series;
- fare-seasonality values island-wide and at SJU, with direction only at BQN and PSE;
- same-route counts and coverage (island-wide, SJU).

Airport quarterly fares, fixed-basket indices, route-level values and DB1C fares are not published.
