# U.S. Electric Grid Operating Data — Exploratory Data Analysis

Exploratory Data Analysis of U.S. electric grid hourly operating data published by the Energy Information Administration under Form EIA-930. The analysis is framed around cost optimisation for corporate electricity procurement and covers energy cost timing, demand forecasting, ESG fuel-mix exposure and grid-stress risk signals for the 2025 calendar year.

---

## Research Question

Can hourly U.S. grid operating data inform electricity cost, procurement, ESG and risk decisions for a corporate finance function?

Four sub-questions drive the analysis:

- At which hours and days is grid electricity cheapest to consume?
- What seasonal patterns characterize annual demand and do they support time-series forecasting for procurement timing?
- What is the grid's hourly fuel composition and what does that mean for Scope 2 carbon reporting?
- Does demand volatility signal elevated price-spike risk and is that volatility predictable?

---

## Dataset

The dataset is sourced from the [U.S. Energy Information Administration Open Data portal](https://www.eia.gov/opendata/) and can be downloaded under **Bulk File Downloads** as `U.S. Electric System Operating Data (2019-present)` (EBA.zip). The full archive contains approximately 73 million hourly records spanning January 2019 to April 2026, covering 48 Balancing Authorities in the contiguous United States.

The analysis is scoped to the 2025 calendar year, yielding approximately 5 million rows after parsing and filtering. Three series types are retained: Demand, Net Generation by fuel source and Interchange (dropped after missingness diagnosis). The eight fuel codes used are Solar, Wind, Natural Gas, Coal, Nuclear, Hydro, Battery and Oil.

The bulk file is not included in this repository due to its size.

---

## Key Findings

**Cost Optimization.** The 06:00 to 10:00 UTC window (U.S. overnight/early morning) consistently has the lowest demand and tightest interquartile spread across all four seasons. Peak-to-trough median demand swing is 19.8%. Weekends show consistently lower demand than weekdays across all top Balancing Authorities.

**Demand Forecasting.** Daily demand follows a clear bimodal seasonal pattern with peaks in winter and summer and troughs in spring and fall. The hour-by-month heatmap acts directly as a procurement decision map where the darkest cells are the hour-month combinations with the highest spot-market price risk.

**ESG and Carbon Exposure.** Natural gas dominates the 2025 utility-scale mix at 40.1%, followed by nuclear at 18.7% and coal at 17.9%. Solar and wind exhibit complementary seasonal trajectories, supporting portfolio-based renewable hedging. EIA-930 excludes distributed generation (rooftop PV), so the reported solar share understates true solar penetration.

**Grid Stress.** Pearson correlation between daily peak demand and 7-day rolling volatility is 0.304 (weak positive). Stress events are weather-driven outliers rather than a continuous function of demand level. Peak demand alone is an insufficient predictor of grid stress.

---

## Assumption and Limitation: Demand as a Proxy for Price

This EDA assumes a positive relationship between electricity demand and electricity price. The EIA-930 dataset does not contain price data, so all cost-optimization findings rest on the assumption that lower demand corresponds to lower spot-market prices. While this is broadly supported by electricity market theory through the merit-order dispatch mechanism, it has not been empirically validated in this analysis. Factors such as transmission constraints, fuel-cost shocks, capacity market dynamics and renewable curtailment can decouple demand from price in practice. Investigating this relationship with actual wholesale pricing data from ISO/RTO locational marginal price feeds is a planned next step and will be the focus of subsequent modelling work.

---

## Methodology

The analysis follows the Analytical Product Life Cycle framework (Seshadri, 2023), focusing on the Business and Data Engineering quadrants. The pipeline proceeds through 24 tasks covering data acquisition, filtering, cleaning and visualisation.

**Data Engineering Pipeline**

- 12 regex patterns applied before parsing to reduce 3,108 raw series to 1,214 relevant series
- JSON parsing and unnesting via jsonlite with batch processing at 300 lines per batch
- Local-time series dropped to avoid daylight-saving artefacts; dataset restricted to 2025
- Metadata extraction from series IDs including BA code, data type and fuel classification (SUN+SNB collapsed into Solar, WND+WNB into Wind)
- Descriptive statistics via psych::describe() run before cleaning to establish a distributional baseline
- Garbage values from EIA sentinel error codes replaced with NAs
- Duplicates removed on composite key of series ID and timestamp
- Missingness diagnosed at four levels (column, BA, fuel type, series type); interchange dropped post-diagnosis
- Outlier detection using a 4×IQR band per series, flagging rather than removing to preserve genuine grid-stress signals

**Visualisations**

Thirteen plots produced across base R, ggplot2 and ggridges, each mapped to at least one sub-question:

- Demand histogram (distribution shape)
- Hourly demand boxplot (cost signal)
- Generation mix bar chart (ESG snapshot)
- Daily demand time series with LOESS smoother (seasonal pattern)
- Hourly demand profile by season (cheapest-hour validation)
- Hour × month demand heatmap (procurement decision map)
- Solar vs wind daily generation (portfolio complementarity)
- Coal vs solar hourly generation (marginal emission window)
- 7-day rolling demand volatility (grid stress timeline)
- Demand by day of week, top 6 BAs (weekend scheduling signal)
- Daily demand faceted by top 6 BAs (regional seasonal signatures)
- Demand ridge plot by season (seasonal risk comparison)
- Peak demand vs volatility scatter with Pearson correlation (stress predictability)

All visuals and code screenshots are embedded in the report document.

---

## Five Data Engineering Decisions

1. **Pre-parse regex filtering** reduces parsing workload proportionally without information loss
2. **UTC-only retention** avoids DST artefacts and BA-specific time-zone quirks documented by EIA
3. **2025 calendar-year slice** trades historical breadth for analytical depth and captures the first full year of standalone battery reporting
4. **Aggregate-demand filter** (-ALL.D.H only) prevents double-counting from partner-pair breakdowns
5. **Interchange dropped** from downstream plots because it is structurally non-conservative across BA pairs per EIA documentation

---

## Data Limitations

- **Demand is derived, not metered.** Each BA calculates hourly demand as Net Generation minus Interchange, so interchange-level error propagates into the demand series even after interchange is dropped
- **Interchange fails conservation of energy.** BA A's reported outflow to BA B frequently does not equal BA B's reported inflow from BA A
- **Distributed generation excluded.** Rooftop PV and small-scale resources are not captured in EIA-930, understating true solar penetration particularly in California, Arizona and Hawaii
- **Demand ≠ Price.** This is an assumption, not a validated relationship. See the [limitation section above](#assumption-and-limitation-demand-as-a-proxy-for-price)

---

## Tech Stack

- **R** as the primary analysis language
- **jsonlite** for JSON parsing of the EBA bulk file
- **data.table** for data wrangling and in-place operations
- **lubridate** for datetime parsing and temporal feature extraction
- **ggplot2** as the primary visualization library
- **ggridges** for ridge density plots
- **base R graphics** for histograms, boxplots and bar charts
- **psych** for descriptive statistics including skewness, kurtosis and trimmed mean
- **knitr / kableExtra** for table formatting
- **RColorBrewer / scales** for color palettes and axis formatting

---

## Next Steps

- Validate the demand-price assumption by joining EIA-930 data with ISO/RTO wholesale locational marginal price feeds
- Fit demand forecasting models (ARIMA, LSTM) on daily demand by BA using lagged demand, temperature and fuel mix as features
- Build a multi-factor stress predictor combining peak demand with weather forecast signals
- Develop a carbon intensity dashboard computing hourly grid emission factors per BA for Scope 2 reporting
- Extend the analysis to the full 2019–2025 archive to quantify coal decline, renewable growth and battery storage ramp-up

---

## Repository Contents

```
├── ALY6040_EDA__Akheem_Amisi.R        R script — full pipeline from acquisition to visualisation
├── ALY6040_EDA__Akheem_Amisi.docx     Written report with code screenshots and plots
├── ALY6040_EDA__Akheem_Amisi.pptx     Presentation slides
└── README.md
```

---

## References

Seshadri, H. (2023). *Analytics for Business Success: A Guide to Analytics Fitness*. Notion Press.

U.S. Energy Information Administration. (2026). *Form EIA-930 — Hourly and Daily Balancing Authority Operations Report*. OMB No. 1905-0129.

U.S. Energy Information Administration. (2026). *Hourly Electric Grid Monitor — About the EIA-930 Data*. https://www.eia.gov/electricity/gridmonitor/about

U.S. Energy Information Administration. (2026). *EIA Open Data Bulk Downloads*. https://www.eia.gov/opendata/
