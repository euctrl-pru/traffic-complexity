# Traffic complexity

Exploratory work on air traffic complexity at the EUROCONTROL Performance Review Unit (PRU). The repository covers two related questions:

1. **Do the complexity scores change with the software version?** Scores are compared between versions of the PRU complexity software (1.2, 1.3, 1.3LAA) and of BADA, the aircraft performance model it uses (3.13.1, 3.13.2, 3.16), and against the published figures.
2. **How can the structure of local traffic be described?** Flight-plan trajectories inside a small box of airspace are turned into direction vectors. Two measures then help to tell one-way, two-way, crossing and mixed traffic apart.

This is research code. Most scripts are meant to be run section by section in an interactive R session, and several need internal PRU data (see [Running the code](#running-the-code)).

## Background

### Complexity score

The score is calculated for airspace above FL100 from flight hours and hours of *interaction* between aircraft:

| Indicator | Formula |
|:--|:--|
| Adjusted density | interaction hours / flight hours × 60 |
| Structural index | (vertical + horizontal + speed interaction hours) / interaction hours |
| Complexity score | adjusted density × structural index |

The method is described in the report [Complexity Metrics for ANSP Benchmarking Analysis](https://www.eurocontrol.int/publications/report-complexity-metrics-ansp-benchmarking-analysis).

### Flow structure

Each pair of consecutive trajectory points is a segment, reduced to a unit direction vector. For all segments starting in a box during a time window, the code calculates:

- **Mean resultant length, R**: the length of the average vector. It is near 1 when all traffic goes the same way and near 0 when directions cancel out.
- **Orientation tensor eigenvalues, λ₁ ≥ λ₂ ≥ λ₃**: how strongly traffic is concentrated along each principal axis, whichever way it flies along it. They sum to 1.

| Pattern | R | λ₁ | λ₂ |
|:--|:--|:--|:--|
| One-way flow | near 1 | near 1 | near 0 |
| Two-way flow on one axis | near 0 | near 1 | near 0 |
| Crossing flows of similar size, or scattered headings | low to moderate | near 0.5 | near 0.5 |

## Contents

### Flow structure

| File | Description |
|:--|:--|
| [four_flow_situations.qmd](four_flow_situations.qmd) | Quarto report, and the best starting point for this topic. Applies the measures to four boxes on 14 July 2025 (English Channel, near Frankfurt, east of Venice, near London Stansted), then repeats the analysis by flight-level band and with boxes of about 20 × 20 NM. |
| [flow_helpers.R](flow_helpers.R) | Functions used by the report: build segments, calculate R and the eigenvalues, detect the main flows, and draw the 3D plots. |
| [point_profiles.R](point_profiles.R) | Downloads flight-plan (FTFM) point profiles from the PRU database and explores them in 3D: a single flight, all flights through a box, and direction vectors. Contains earlier versions of several functions in `flow_helpers.R`. |
| [flight_info_regions.R](flight_info_regions.R) | Draft script that maps airspace boundaries and extracts flights crossing Spain. |

### Version comparison

| File | Description |
|:--|:--|
| [compare_files.R](compare_files.R) | Compares complexity results between software and BADA versions, by airspace unit and flight level, and the portal data with the new data by air navigation service provider (ANSP). |
| [compare_files.ipynb](compare_files.ipynb) | Python notebook comparing the published workbook with the database extracts for 2018 and 2019, with saved outputs. |

### Small experiments

| File | Description |
|:--|:--|
| [BM.R](BM.R) | Simulates and plots Brownian motion with drift, as a trial model of position uncertainty. Uses base R only. |
| [vignette.R](vignette.R) | Small self-contained example of the `rddr` package: builds a square sector and finds where a flight enters and leaves it. |

### Interactive plots

Both are standalone pages. Download them and open them in a browser.

| File | Description |
|:--|:--|
| [flight_3d.html](flight_3d.html) | One flight in 3D, comparing its FTFM (flight plan) and CTFM (flown) profiles. |
| [h3_flights_3d.html](h3_flights_3d.html) | Five FTFM flights passing through one H3 hexagonal grid cell. |

### Data

| File | Description |
|:--|:--|
| `Excels/Traffic_Complexity_Scores_2.xlsx` | Published PRU complexity workbook: daily values per ANSP for 2017 to 2019. The `META` sheet defines the columns and formulas. |
| `Excels/complexity_<date>_PRU<version>_BADA<version>.csv` | Output of the complexity software for one day, per airspace unit and flight level. **Tab-separated** despite the extension. The days are 15 January, 7 April and 26 May 2019. The `_noctfm` suffix marks a separate run variant. |
| `Excels/ft_by_state.csv` | Difference in `FT` per airspace unit between PRU 1.2 and PRU 1.3. |
| `Excels/ft_by_state_1.2_vs_1.3.csv` | Difference in `TXS` per airspace unit between BADA 3.13 and BADA 3.16. The file name does not match the content. |
| `query` | Parquet file without an extension: daily complexity per ANSP and flight level, 2018 to 2019, BADA 3.13.1. |

Main columns in the software output: `UNIT_CODE` (airspace unit), `FL` (flight level), `FT` (flight time), `TX` (interaction time), and `TXH`, `TXV`, `TXS` (horizontal, vertical and speed interactions). The SQL in `compare_files.R` divides the time columns by 12 to get hours.

### Other files

| File | Description |
|:--|:--|
| `.here` | Marks the project root for the R package `here`. |
| `sqlnet.log` | Oracle client error log, not needed by any script. |
| [.github/workflows/publish-html.yml](.github/workflows/publish-html.yml) | Publishes the latest HTML file to GitHub Pages. |

## Running the code

### Requirements

- **R** 4.1 or later. From CRAN: `tidyverse`, `arrow`, `plotly`, `here`, `knitr`, `conflicted`, `withr`, `htmlwidgets`, `sf`, `rnaturalearth`, `fs`.
- **PRU R packages**, depending on the script: `eurocontrol`, `trrrj`, `airac`, `rddr`.
- **[Quarto](https://quarto.org)** for the report.
- **Python** with `pandas`, `pyarrow`, `openpyxl`, `numpy` and `matplotlib` for the notebook.

### What you can run

| File | Needs |
|:--|:--|
| `BM.R`, `vignette.R` | Nothing beyond the packages |
| `four_flow_situations.qmd` | Two extracts in `data-raw/`: `ftfm_four_boxes_2025-07-14.parquet` and `ftfm_four_boxes_20nm_2025-07-14.parquet` |
| `compare_files.ipynb` | `cplx_raw.parquet` and `cplx_raw_13.parquet` |
| `compare_files.R` | The same two files, and access to the PRU Oracle database |
| `point_profiles.R` | Access to the PRU Oracle database |
| `flight_info_regions.R` | A local airspace file (its path is hard-coded) and objects created in other sessions |

Parquet files are excluded by `.gitignore`, so the extracts above are not in the repository.

Some scripts also need small changes before they run:

- `compare_files.R` and `compare_files.ipynb` read the CSV and Excel files from the project root, but these are now in `Excels/`.
- `compare_files.R`, `point_profiles.R` and `flight_info_regions.R` use some objects before, or without, creating them. Run them in sections, not from top to bottom.

### Rendering the report

With the two extracts in `data-raw/`:

```sh
quarto render four_flow_situations.qmd --to html -M embed-resources:true
```

`embed-resources` puts everything in one file, which is required for publishing.

## Publishing to GitHub Pages

When a change to an `.html` file is pushed to `main`, the workflow publishes the **most recently committed** HTML file as the home page of the site. If several files were last changed in the same commit, the first one alphabetically is used. The workflow can also be started by hand from the **Actions** tab.

- Only that one file is published, so it must be self-contained.
- The workflow does not render the Quarto report, because its data is not in the repository. To publish the report, render it as above and commit `four_flow_situations.html`.

**One-time setup:** in **Settings → Pages**, set **Source** to **GitHub Actions**. Pages for a private repository requires a paid GitHub plan, and the site is normally public even when the repository is private. Check that the content can be made public before enabling it.
