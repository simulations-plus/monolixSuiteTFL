# monolixSuiteTFL

Helper functions to assemble **T**ables, **F**igures, and **L**istings for
reporting with the Monolix and PKanalix applications of MonolixSuite.

The package reads a loaded Monolix or PKanalix project through
`lixoftConnectors` and turns the results into report ready tables, listings, and
plots. The table and listing builders return data frames; pass them through
`styleTFL()` to get `flextable` objects that drop straight into Word or
PowerPoint reports via `officer`.

## Installation

```r
# install.packages("remotes")
remotes::install_github("simulations-plus/monolixSuiteTFL")
```

### MonolixSuite and lixoftConnectors

Every function reads the loaded project through `lixoftConnectors`, so a working
MonolixSuite installation is required at runtime. `lixoftConnectors` is declared
under `Suggests` rather than `Imports` because it is distributed with
MonolixSuite instead of a package repository, and so cannot be installed
automatically. Install it from your MonolixSuite installation, then initialize
the connection before calling any function:

```r
library(lixoftConnectors)
initializeLixoftConnectors(software = "monolix")   # or "pkanalix"
```

## Usage

Load a project, then build the piece you need:

```r
library(monolixSuiteTFL)
library(lixoftConnectors)

initializeLixoftConnectors(software = "monolix")
loadProject("path/to/project.mlxtran")

# Population parameter estimates with uncertainty, as a report ready flextable
styleTFL(tablePopulationParameterEstimates())

# QQ plot of standardized random effects
plotQQStandardizedRandomEffects()
```

Every table and listing function returns a data frame. Pass it through
`styleTFL()` to produce a report ready `flextable`; `styleTFL()` also styles
your own data frames.

## What's included

### Tables

| Function | Purpose |
| --- | --- |
| `tablePopulationParameterEstimates()` | Population parameter estimates with their uncertainties |
| `tableContinuousCovariateSummary()` | Summary statistics for continuous covariates |
| `tableCategoricalCovariateSummary()` | Summary counts for categorical covariates |
| `tableCovariateModelBuilding()` | Covariate model building results |
| `tableRunHistory()` | Run history across model iterations |
| `tableExclusions()` | Summary of excluded observations |
| `tableNCAConcentration()` | NCA concentration summary |
| `tableNCAParameters()` | NCA parameter summary |
| `tableNCARatios()` | NCA parameter ratios |
| `tableBEResults()` | Bioequivalence results |

### Listings

| Function | Purpose |
| --- | --- |
| `listingExclusions()` | Listing of excluded observations |
| `listingDosingRegimen()` | Dosing regimen listing |
| `listingAbbreviation()` | Abbreviations used in the report |
| `listingNCAConcentration()` | NCA concentration listing |
| `listingNCAParameters()` | NCA parameter listing |
| `listingNCARatios()` | NCA ratio listing |

### Figures

| Function | Purpose |
| --- | --- |
| `plotQQStandardizedRandomEffects()` | QQ plot of standardized random effects |
| `plotAbsIWRESScatterPlot()` | Scatter plot of absolute individual weighted residuals |

### Styling and helpers

| Function | Purpose |
| --- | --- |
| `styleTFL()` | Format and style a data frame as a `flextable` |
| `getDescriptiveStatsMetrics()` | Available descriptive statistics metrics for summary tables |
| `renderReport()` | Render a Quarto report and repair its Word output (see below) |

## Quarto reports in Word

Render Quarto reports that contain `styleTFL()` tables with `renderReport()`
instead of `quarto::quarto_render()`:

```r
renderReport("report.qmd")
```

It renders the report, then repairs every Word file the render wrote:

- **Tables.** Quarto puts a cross-referenced table (`label: tbl-...` with
  `tbl-cap`) in a layout table together with its caption. When the table is a
  flextable, the layout cell ends with the table, and Word reports the whole
  file as corrupted. `renderReport()` closes each such cell with an empty
  paragraph.
- **Comments.** Pandoc writes Word comments in the classic format, which cannot
  be replied to or resolved. `renderReport()` adds what Word needs to show them
  as modern comments (`modernComments = FALSE` skips this).

The repairs change no content, work with any `reference-doc`, and are safe to
repeat. Other arguments are passed to `quarto::quarto_render()`, for example
`execute_params`. The result lists, per Word file, how many cells were closed
and comments upgraded.

## Requirements

- R (>= 4.2.0)
- A MonolixSuite installation providing `lixoftConnectors` (required at runtime; see above)
- Imports: `ggplot2`, `dplyr`, `tidyr`, `rlang`, `purrr`, `stringr`, `tibble`, `tidyselect`
- Suggests: `lixoftConnectors`, `flextable`, `officer`, `haven`, `readxl`, `knitr`;
  `quarto` and `zip` for `renderReport()`

## License

MIT License. See [LICENSE](LICENSE).
