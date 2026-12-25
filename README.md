# Cricket Chirps Explorer

An interactive R Shiny app exploring the `modeldata::crickets` dataset. Users can filter by species, switch between scatter, histogram, and boxplot views, and toggle a linear trendline confidence band.

## How to Run
Install the required packages and run the app locally in R:

```r
install.packages(c("shiny", "tidyverse", "modeldata", "bslib"))
shiny::runApp()
