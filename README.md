# Downstream Effects of Redlining

## What is this GitHub repository all about?

**This project explores the long term effects of historial redlining on present-day socioeconomic conditions. We use spatial data visualization, and an interactive Shiny application to examine relationships between historical redlinging grades and contemporary neighborhood conditions. There are 5 main folders**

| Folder | Description |
| --- | --- |
| data | Contains all datasets used in our project. |
| eda | Contains exploratory data analysis. |
| appx | Contains our case study and team proposal. |
| Downstream_Effects_of_Redlining | Contains our Shiny app. |
| figures | Contains our bivariate maps. |


## What software (with the version numbers) need to be installed to run the code contained in this GitHub repository, eg, R version 4.4.3+ and RStudio 2024.12.1 Build 563?

**The following software is recommended to run this project :**

- R version 4.4.3 or later.
- Rstudio 2024.12.1 Build 563 or later.
- Git

The following R packages are suggested for running the spatial analysis and Shiny application:

```r
install.packages(c(
  "tidyverse",
  "sf",
  "shiny",
  "leaflet",
  "ggplot2",
  "biscale",
  "cowplot",
  "here"
))
```


## What steps need to be taken to run the code contained in this GitHub repository? Think about the steps you did at the beginning of the semester to prepare your machine for class.

- Install R and RStudio on your computer.
- Clone the GitHub repository.
- Open project.Rproj.
- Install the required R package listed above.
- Navigate to the Downstream_Effects_of_Redlining folder
- Open the Shiny application and click Run App in Rstudio


**For final version, you should open project.Rproj and find Downstream_Effects_of_Redlining folder to open in R and then explore our shiny app.**


## What does the expected output look like? You can use one or more screenshots of the main features.

**The expected output is an interactive Shiny application that allows users to explore the relationship between historical redlining and present-day socioeconomic conditions.

The project's visualizations include: 

- Geographic maps displaying historical redlining grades.
- Maps illustrating contemporary neighborhood conditions
- Bivariate maps showing relationships between different variables
- Exploratory visualization comparing socioeconomic conditions across neighborhoods and cities
  




