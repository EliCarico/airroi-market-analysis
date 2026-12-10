# AirROI Short-Term Rental Market Analysis

An open-ended outside analysis of publicly available Airbnb data from [AirROI](https://www.airroi.com/data-portal/regions/north-america) across ten Southeastern U.S. markets. The goal: turn AirROI's public datasets into insights and tools that are useful to hosts, investors, property managers, and corporate travel buyers.

The project has three parts:

| Component | What it answers | Tools |
|---|---|---|
| [Per Diem Analysis](notebooks/per_diem_analysis.ipynb) | Where can a hotel-sized Airbnb compete with (or command a premium over) the federal per diem lodging rate? | Python, pandas, matplotlib |
| [Market Analysis Dashboard](https://eli-carico-market-analysis-dashboard.share.connect.posit.cloud/) | What do the nearest competing listings charge, and how dense is the neighborhood around each property? | R, Shiny |
| [Amenities & Attributes Dashboard](https://eli-carico-amenities-attributes-dashboard.share.connect.posit.cloud/) | Which amenities and listing attributes are associated with higher nightly rates, and how common are they? | R, Shiny |

## 🔗 Live Dashboards

- **Market Analysis Dashboard** → https://eli-carico-market-analysis-dashboard.share.connect.posit.cloud/
- **Amenities & Attributes Dashboard** → https://eli-carico-amenities-attributes-dashboard.share.connect.posit.cloud/

## Markets

Asheville · Carolina Beach · Charlotte · Durham · Gatlinburg · Myrtle Beach · Pigeon Forge · Raleigh · Williamsburg · Wilmington

## Data

All data comes from the [AirROI North America data portal](https://www.airroi.com/data-portal/regions/north-america), plus GSA federal per diem lodging rates.

| File | Description |
|---|---|
| `data/All_Listings_Data.csv` | Listing-level attributes for ~2,900 listings (bedrooms, baths, guests, amenities, coordinates, trailing-12-month average rate, etc.) |
| `data/All_Past_Calendar_Rates.csv` | Monthly revenue, reserved days, and average rate per listing, July 2025 – June 2026 |
| `data/All_Per_Diem_Rates.csv` | Monthly GSA federal per diem lodging rates for each market, July 2025 – June 2026 |

AirROI's Future Calendar Rates and Aggregate Reviews datasets were available but not used.

---

## 1. Airbnb vs. Federal Per Diem

**Question:** For a traveler who would otherwise book a standard hotel room, how does Airbnb pricing compare to the federal per diem lodging rate?

**Method**
- Kept only hotel-comparable listings: ≤ 4 guests, ≤ 2 bedrooms, 1 bath.
- Calculated a monthly effective nightly rate (revenue ÷ reserved days, or the average listed rate when there were no bookings) and added an estimated **15% Airbnb guest service fee**.
- Added **5%** to the per diem rate as a lodging adjustment.
- Averaged both by market over July 2025 – June 2026.

![Average Airbnb price vs federal per diem by market](images/avg_airbnb_vs_per_diem.png)

| Market | Avg Airbnb Price | Federal Per Diem (adj.) | Difference |
|---|---:|---:|---:|
| Asheville | $157.82 | $131.51 | $26.30 |
| Carolina Beach | $232.64 | $141.40 | $91.24 |
| Charlotte | $175.44 | $137.55 | $37.89 |
| Durham | $144.69 | $127.05 | $17.64 |
| Gatlinburg | $249.56 | $115.50 | $134.06 |
| Myrtle Beach | $198.54 | $138.25 | $60.29 |
| Pigeon Forge | $233.04 | $115.50 | $117.54 |
| Raleigh | $148.29 | $137.55 | $10.74 |
| Williamsburg | $227.42 | $127.75 | $99.67 |
| Wilmington | $187.91 | $141.40 | $46.51 |

### Key findings

**Hotel-competitive markets (Airbnb within $30 of per diem): Raleigh, Durham, Asheville.**
Small Airbnbs here are priced close to what a government or corporate traveler is reimbursed for lodging, which makes them a realistic alternative to hotels for business and extended-stay travel.

![Hotel-competitive markets](images/hotel_competitive_markets.png)

**Premium leisure markets (Airbnb exceeds per diem by ≥ $90): Gatlinburg, Pigeon Forge, Williamsburg, Carolina Beach.**
Hosts in these vacation markets command a large premium over the government benchmark, so demand is driven by leisure travel rather than per-diem travelers.

![Desirable markets](images/desirable_markets.png)

**Same per diem, different stories.** Carolina Beach and Wilmington share a per diem rate, but Carolina Beach Airbnbs run consistently higher with a much sharper summer peak, while Wilmington stays steadier year-round.

![Carolina Beach vs Wilmington](images/carolina_beach_vs_wilmington.png)

Gatlinburg and Pigeon Forge, which also share a per diem rate, track each other closely in Airbnb price throughout the year.

![Gatlinburg vs Pigeon Forge](images/gatlinburg_vs_pigeon_forge.png)

---

## 2. Market Analysis Dashboard

**[Open the dashboard →](https://eli-carico-market-analysis-dashboard.share.connect.posit.cloud/)**

An interactive map that shows each listing in the context of its closest competitors.

- For every listing with an exact location, finds its **5 nearest neighbors** (k-nearest neighbors on great-circle distance, `spdep`).
- Each listing is drawn as a circle whose **color** is the neighbors' average trailing-12-month nightly rate and whose **radius** is the average distance to those neighbors, so you can see high-value clusters and how dense or sparse an area is at a glance.
- Filters: market, bedrooms, baths, neighbor average value, and average distance to neighbors.
- Click a circle for neighbor stats, or a point for the listing's own rate, bedrooms, and baths.

**Use case:** A host or investor can see what comparable nearby properties earn before setting a price or buying in a neighborhood.

## 3. Amenities & Attributes Dashboard

**[Open the dashboard →](https://eli-carico-amenities-attributes-dashboard.share.connect.posit.cloud/)**

Sortable tables that compare average nightly rates for listings **with vs. without** each amenity (e.g., hot tub, pool) or true/false listing attribute.

- **Rate_diff:** average rate with the feature minus average rate without it.
- **Saturation:** share of listings in the selection that have the feature, so you can spot features that are both valuable and uncommon.
- Filters: a single market or all markets, bedrooms, baths, and a saturation range.

**Use case:** A host deciding which upgrade to make can look for amenities with a high rate difference and low saturation in their market.

> **Note:** Rate differences are simple averages, not causal estimates. Larger properties tend to have more amenities, so use the bedroom and bath filters to compare like with like.

---

## Running Locally

**Python notebook**
```bash
pip install -r requirements.txt
cd notebooks
jupyter notebook per_diem_analysis.ipynb
```

**Shiny dashboards** (R 4.1+)
```r
install.packages(c("shiny", "tidyverse", "spdep", "leaflet", "scales", "DT"))

# From the repo root:
shiny::runApp("dashboards/market-analysis")
shiny::runApp("dashboards/amenities-attributes")
```
Each app looks for `All_Listings_Data.csv` in its own folder first (how it is deployed) and otherwise reads it from `data/`.

## Acknowledgments

Data provided by [AirROI](https://www.airroi.com/). Per diem rates from the [U.S. General Services Administration](https://www.gsa.gov/travel/plan-book/per-diem-rates). This is an independent analysis and is not affiliated with or endorsed by AirROI.
