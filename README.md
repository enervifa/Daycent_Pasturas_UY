**ViSimPasturas-Uruguay** is an interactive **RShiny app** for visualizing pasture biomass simulations in Uruguay across agroecological regions. Simulations were generated using **DayCent** model, covering a period of 92 years (1930–2021). This tool provides valuable insights into forage availability over time and space, supporting livestock planning and resource management.

**🚀 Link to the app:**  [https://enervifa.shinyapps.io/Daycent_Pasturas_III/](https://enervifa.shinyapps.io/Daycent_pasturas_III/)

---

## 🌱 Key Features

- Biomass simulations (kg/ha) for natural pastures by **agroecological region** and **dominant soils**
- Yearly and seasonal summaries 
- Quantile-based summaries supporting planning management
- Simple **interactive visualization** using **RShiny**
- Integration of zone shapefiles for geographic context of the user

---

## Repository Structure

```text
ViSimPasturas-Uruguay/
├── app.R                               # Main Shiny app file
├── README.md                           # This file
├── daycent_data.csv                    # Simulated pasture production data (daily)
├── percentiles_decenfeb.csv           # Quantile summaries for Feb–Dec
├── observed.csv                        # Observed or comparative biomass data
├── overlay_stats_R.xlsx               # Statistical comparison outputs (e.g. vs CONEAT)
├── zonas_agroecologicas_latlon_SecPol # Agroecological shapefile data
├── Agroecol por suelos/               # Supplementary zone-soil mapping (folder)
└── LICENSE                             # MIT license
```
---

👥 Authors

Eliana Nervi Faggiani & Walter Baethgen

Instituto Nacional de Investigación Agropecuaria (INIA), Proyecto FPTA 358, Montevideo, Uruguay

---

---

## What's new in v1.1 (user experience)

- The app starts with the shapefiles that are in this repository (`Agroecol por suelos/ClaaseMapaVIs_proj` and `zonas_agroecologicas_latlon_SecPol`).
- Same map, colours and zones. Choose a zone by clicking the map **or** from the list in the sidebar; the zone is outlined and zoomed.
- Summary cards for the selected zone: median annual production, best and critical season, and the production reached in 9 of 10 years.
- Seasonal chart shows the simulated median with 25-75% and 5-95% bands next to the observed data; monthly chart merges the boxplots and percentile lines.
- New **Planificación** tab: choose a probability (50-95%) and get the biomass reached or exceeded in each season and year.
- Data table filtered to the selected zone, readable column names, CSV downloads.
- Model performance tab adds a simulated vs observed plot with a 1:1 line.
- Charts resize with the window (no fixed widths or scroll boxes), and the code went from ~4,000 to ~800 lines (one function per chart instead of one copy per zone).

Required R packages: `shiny`, `shinydashboard`, `leaflet`, `sf`, `plotly`, `DT`, `dplyr`, `tidyr`, `readxl`, `viridisLite`, `RColorBrewer`.


📸 Preview 
![screenshot](screenshot.png)





---


