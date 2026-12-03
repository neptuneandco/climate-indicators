# Pelagic ocean and climate indicators
This repository includes the code used to create the Pelagic Ocean and
Climate Indicators chapter of the SAFE report. In 2026 the code in this repo was
put into a quarto book for easier rendering and to eliminate the copy-paste into
a word document. The Quarto book is rendered to a word document for now. 

## Updating the chapter: one command

From RStudio, with no terminal: open `run_all.R`, check the settings near its top
(report year, render, export, refresh) and click **Source** (Cmd+Shift+S on a Mac,
Ctrl+Shift+S on Windows). Each run first loads every R package it needs in a fresh R
session and installs from CRAN any that are missing or will not load;
the first render installs `elementalist` and `nmfspalette` from GitHub. It needs R
4.4 or later, RStudio and Quarto. The same from a terminal:

```sh
Rscript run_all.R              # report year = latest complete year on the ERDDAP sources
Rscript run_all.R 2025         # a particular report year
Rscript run_all.R --no-render  # pull the data only
Rscript run_all.R --no-pull    # render and export from the data already pulled
Rscript run_all.R --refresh    # ignore the download caches and pull everything again
Rscript run_all.R --no-export  # the book only, without the exports
```

`run_all.R` picks the report year, writes it to `report_year.txt`, runs every
automated data pull (SST, ocean color, median phytoplankton size, temperature at
depth, ocean pH, the fronts, and the MD50 input to the bigeye forecast), then renders the
book to Word in `_build/`. Each pull's output is in `_logs/`. It lists any input
that is still made by hand, and does not render until those exist.

There is no report year written into any script. "Latest" means the latest
*complete* calendar year that all the monthly sources have, because an annual mean
of part of a year is biased by the seasonal cycle. A year that is not complete on
the server stops the run with a message saying which months are missing.

Re-runs are quick. Each pull caches the months it has downloaded, keyed by dataset
and month, and re-checks a few of them against the server every run; if the server
has reprocessed a dataset, that dataset is pulled again. The ERDDAP rules (months
from each dataset's time axis, report-year grids, caching) are in `R/erddap.R`; the
year logic is in `R/report_year.R`.

`--no-pull` (or `pull = FALSE` in the settings) skips the pulls and renders and
exports from the data already on disk, for the year in `report_year.txt` unless
another is given. Use it when a run pulled everything but did not render.

The empty `.here` file tells `here::here()`, which the chapters use to find their
files, that this folder is the project's root. Without it, a copy of the folder
with no `.git` (a zip download) placed inside another project, such as beside
`run_ps_pipeline.R` in the PS pipeline, would look for its files in that project
instead. `run_all.R` checks this before the pulls, and adds the file if it is missing.

### Exports

While the book renders, the chapters also write everything they export, so other
tools have one place to read from:

- **Portal CSVs:** annual series and anomalies in `PelagicClimate_<year>/`. These
  cover CO2, pH, SST, temperature at depth, chlorophyll and median phytoplankton
  size, plus storm counts and the ACE index.
- **Indicator Dashboard CSVs:** one per indicator, `<ID>_Dashboard_Data_<year>.csv`
  in `Indicator_Dashboard/Data/`.
- **Standalone figures:** PDF and PNG time series and maps, in each indicator's folder.

The export lines in the chapters read `if (EXPORT) ...`. `EXPORT` is set in
`_common.r` from the `CLIMATE_EXPORT` environment variable, which `run_all.R` sets.
An ordinary `quarto render` writes nothing, as before.

`run_all.R` then builds the dashboard's two input files with the existing scripts.
`Indicator_Dashboard/Data/Aggregate_Dashboard_Data.Rmd` makes
`Dashboard_Data_<year>.csv`, and `Indicator_Dashboard/PreProcessing/map_data_for_dashboard.R`
makes `Dashboard_Map_Data_<year>.csv`. It then points the dashboard's
`resource_files` at that year and lists what was written. The two scripts take the
year from `report_year.txt`, like the chapters. The dashboard opens on the newest
year whose two files are both present. Publishing the dashboard to Posit Connect is
still a manual step.

### SAFE_outputs

At the end of a run that rendered, `run_all.R` copies what goes into the SAFE report
into `SAFE_outputs/<year>/`: the chapter in Word and each captioned figure as a PNG,
taken from the Word file and named by its figure number (`figures/Figure_3.4-01.png`
and so on), with a `README.txt` that lists them. The PS pipeline does the same with
the same code (`R/safe_outputs.R`), so both chapters hand over their results in one
layout. Git ignores the folder. The PS pipeline, which also reads this chapter's
climate values, is in the private repository
[github.com/neptuneandco/safe-protected-species](https://github.com/neptuneandco/safe-protected-species).

Not exported: the raw-download "save a copy" lines (CO2, RONI, PDO, NPGO) stay
commented out, and chapters 12-15 are not in the book (see below).

Still by hand: the indicator summary figures in `StoryLines_and_Tables/` (a new
`Indicator-Table-<year>_newFont.png` each year), and chapters 12-15, which need
PIFSC Oracle credentials. No step needs PyFerret any more; the `.jnl` scripts are
kept for reference and for checking the R versions against.

The R pulls were checked against PyFerret 7.6.3 running the `.jnl` scripts on the
same data (November 2026). The monthly SST, chlorophyll and MD50 series, the maps,
and the fronts files agree to float precision; the series also reproduce the
PyFerret values in `Indicator_Dashboard/Data/Dashboard_Data_2025.csv`. Each script's
header lists what it copies from Ferret (area means weighted by cos(latitude) with
boundary cells counted in part, months weighted by their length in days) and the
few Ferret quirks it does not copy.

The fronts (`Fronts/get_fronts_data.R`, which replaced `SAFE_clim_data_download.jnl`)
reproduce the PyFerret method by default: each year's "Jan-Mar average" there is
weighted about 1/4 January, 1/2 February, 1/4 March (how Ferret's `@ave` treats a
date range), and the "Jan-Mar" climatologies average the months PyFerret's
`seasonal_reg@MOD` puts in its first season. Because of how that season's edges meet
the datasets' time stamps, those are January-April for chlorophyll and
January-March plus 9 Decembers for SST. Setting `Q1_METHOD <- "equal"` at the top
of the script uses plain January-March means for both instead. The script also downloads the TZCF index the chapter
uses (`longline-front-<year+1>-add-clim.csv`) from OceanWatch's longline
indicators page. The chapter reads fronts files from either PyFerret or the R script:
it takes the year from either kind of time axis and puts both in -180 to -120
longitudes.

## Files

The files needed to render the quarto book:
- `_quarto.yaml` is the main configuration file for the quarto book. 
- `_common.R` contains the packages and variables that are used in all 
indicator chapters. The report year is no longer set here: it is read from
`report_year.txt` (or the `RPT_YR` environment variable), which `run_all.R` writes.
- `run_all.R` runs every data pull and renders the book (see above).
- `R/` holds the helpers the data pulls share.
- `index.qmd` contains the introductory text in the chapter, and calls all the 
subsequent indicator chapters. 
- All the chapter indicator quarto (.qmd) files. The most current indicators are:
  - `01-Atmospheric-Carbon-Dioxide.qmd` 
  - `02-Oceanic-pH.qmd`
  - `03-El-Nino-Southern-Oscillation.qmd`
  - `04-Pacific-Decadal-Oscillation.qmd`
  - `05-North-Pacific-Gyre-Oscillation.qmd`
  - `06-Tropical-Cyclones.qmd`
  - `07-Sea-Surface-Temperature.qmd`
  - `08-Temperature-at-Depth.qmd`
  - `09-Ocean-Color.qmd`
  - `10-North_Pacific_Subtropical_Front_(STF)_and_Transition_Zone_Chlorophyll_Front_(TZCF).qmd`
  - `11-Median-Phytoplankton-Size.qmd`
  - `12-Fish-Community-Size-Structure.qmd` Yet to be updated to fit in the Quarto
  book. Will not render as is. 
  - `13-Bigeye_Weight_per_Unit_Effort.qmd` Yet to be updated to fit in the Quarto
  book. Will not render as is. 
  - `14-Bigeye_recruitment_index.qmd` Yet to be updated to fit in the Quarto
  book. Will not render as is. 
  - `15-Bigeye-Forecast.qmd` Yet to be updated to fit in the Quarto book. 
  Will not render as is. 
- `References.bib` contains the BibTex formatted references used across all 
indicators.
- `apa.csl` sets the APA formatting style for the references.
- `SAFE-Reference-Doc-ForBook.docx` serves as the style template for Quarto. 

Each indicator Quarto (.qmd) file includes the following:

- Information on accessing the data used for the indicator
- Information on any data wrangling done outside the Quarto file
- Code used to wrangle data and calculate indicator properties
- Code used to generate indicator text and figures. 
  - There are some checks coded in when indicators change and the text need to
  be updated. These will render as code blocks and need to be commented out
  once the text has been updated. 

The Oceanic pH, Sea Surface Temperature, Temperature at Depth, Ocean Color, and
Median Phytoplankton Size indicators each have a data-pull script in their
eponymous folder (`get_*.R`). `run_all.R` runs them all; each can also be run on
its own (`Rscript Ocean_Color/get_chl_data.R`), using the year in `report_year.txt`.

## Questions? Comments? Corrections?
Please open an issue or email Johanna.Wren@noaa.gov

---

### Disclaimer
This repository is a scientific product and is not official communication 
of the National Oceanic and Atmospheric Administration, or the United 
States Department of Commerce. All NOAA GitHub project code is provided on 
an ‘as is’ basis and the user assumes responsibility for its use. Any 
claims against the Department of Commerce or Department of Commerce bureaus 
stemming from the use of this GitHub project will be governed by all 
applicable Federal law. Any reference to specific commercial products, 
processes, or services by service mark, trademark, manufacturer, or otherwise, 
does not constitute or imply their endorsement, recommendation or favoring by 
the Department of Commerce. The Department of Commerce seal and logo, or the 
seal and logo of a DOC bureau, shall not be used in any manner to imply 
endorsement of any commercial product or activity by DOC or the United 
States Government.

### License
This repository uses the GNU General Public License v3.0 (GPL-3).
Additionally, Software code created by U.S. Government employees 
is not subject to copyright in the United States (17 U.S.C. §105). 
The United States/Department of Commerce reserves all rights to 
seek and obtain copyright protection in countries other than the 
United States for Software authored in its entirety by the Department 
of Commerce. To this end, the Department of Commerce hereby grants 
to Recipient a royalty-free, nonexclusive license to use, copy, and 
create derivative works of the Software outside of the United States.
See LICENSE for further details.
