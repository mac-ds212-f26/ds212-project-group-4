# Downstream Effects of Redlining

## What is this GitHub repository all about?

This project explores the relationship between historical redlining and present-day socioeconomic conditions in selected American cities.
Using exploratory data analyses, spatial visualization, and finally an interactive Shiny application, we are interested in whether historically
redlined neighborhoods continue to experience socioeconomic disadvantages.
Our analysis focuses on contemporary household income across 15 U.S. urban areas, examining geographical patterns and spatial associations between
census tracts and their neighbors.

Our principal data sources are the 2020–2024 American Community Survey five-year estimates, the Historic Redlining Indicator (HRI), and digitized historical HOLC maps from Mapping Inequality.

- [Project website and report](https://mac-ds212-f26.github.io/ds212-project-group-4/)
- [Interactive Shiny application](https://01a267b8-76c0-61e8-5b0f-c71b6c0ef5cc.share.connect.posit.cloud)
- [Final project presentation](https://mac-ds212-f26.github.io/ds212-project-group-4/presentation.html)

| Folder or file | Description |
| --- | --- |
| `data/` | Raw and processed datasets used in our project. |
| `eda/` | Individual exploratory data analyses. |
| `appx/` | Our case study and team proposal. |
| `Downstream_Effects_of_Redlining/` | Our Shiny application and its supporting datasets. |
| `figures/` | Spatial visualizations and statistical maps. |
| `wa/` | Individual writing assignments. |
| `index.qmd` | Final project report. |
| `interactive-explorer.qmd` | Website page containing the interactive Shiny application. |
| `_quarto.yml` | Quarto website configuration. |
| `renv.lock` | Recorded R package environment. |
| `presentation/` | Final presentation slides (PDF) and recorded presentation (MP4). |
| `presentation.qmd` | Website page containing the final project presentation and accompanying slides. |

## What software (with the version numbers) need to be installed to run the code contained in this GitHub repository?

**The following software is recommended to run this project :**

- R version 4.4.3 or later.
- Rstudio 2024.12.1 Build 563 or later.
- Quarto version 1.8.25 or later.
- Git

The principal R packages used in the spatial analysis and Shiny application are `shiny`, `bslib`, `sf`, `dplyr`, `scales`, `spdep`, `leaflet`, `htmltools`, and `ggplot2`.

The project uses `renv` to manage R package dependencies.

The `renv.lock` file records the package versions used in the project to facilitate reproducibility.

## What steps need to be taken to run the code contained in this GitHub repository? Think about the steps you did at the beginning of the semester to prepare your machine for class.

- Install R and RStudio on your computer.
- Clone the GitHub repository.
- Open project.Rproj.
- Restore the project's R package environment by running the following command in the R console:

   ```r
   renv::restore()
   ```
- Navigate to the Downstream_Effects_of_Redlining folder
- open `app.R` in RStudio
- Click **Run App** to launch the interactive Shiny application.

To render the complete project website, run the following command in the Terminal from the project root:

```bash
quarto render
```

## What does the expected output look like? You can use one or more screenshots of the main features.

The expected output is the project website, which contains our final report, exploratory data analyses, recorded presentation and slides, and interactive Shiny application.
The application allows users to explore the relationship between historical redlining and contemporary household income across 15 U.S. urban areas.

The project's visualizations include: 

- Geographic maps displaying historical HOLC boundaries and redlining grades.
- Maps illustrating contemporary mean household income by census tract and demographic group.
- Side-by-side maps comparing Historic Redlining Indicator (HRI) scores and household income.
- Univariate and bivariate Local Indicators of Spatial Association (LISA) maps and corresponding Moran scatterplots.
- Comparison maps displaying focal tract values and neighboring averages used in the spatial analyses.

Users can select an urban area, demographic group, and significance threshold where applicable, and hover over census tracts to view additional information.


### Spatial analysis

### Historical redlining

The historical redlining map displays the original HOLC boundaries and residential security grades for the selected urban area.

![Historical redlining in the Twin Cities](assets/readme/historical-redlining.png)

### Historical redlining and contemporary income

The side-by-side maps allow users to compare historical redlining scores with contemporary household income across census tracts.

![HRI and household income in Atlanta](assets/readme/hri-income.png)

The spatial analysis tabs display local spatial patterns alongside Moran scatterplots and summary statistics.

![Bivariate spatial analysis in Atlanta](assets/readme/spatial-analysis.png)

Additional comparison maps display focal tract values and neighboring averages, providing geographical context for the spatial analysis.

![Focal tract HRI and neighboring income in Atlanta](assets/readme/spatial-comparison.png)

