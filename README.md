# Card Sort Analyser

A Shiny app for analysing open card sort results: summary stats, a card similarity matrix and hierarchical clustering.

## Run

- In VS Code, open `app.R` and click the **Run Shiny App** button (Posit Shiny extension), or
- in an R terminal: `shiny::runApp()`

## Input format

A CSV or Excel file in the wide layout (one row per participant, one column per card) or the long layout (one row per card placement); the layout, separator and encoding are detected:

| participant | card           | category  |
|-------------|----------------|-----------|
| P1          | Housing        | Living    |
| P1          | Tuition fees   | Money     |

See `data/sample_cardsort.csv`.

## Structure

```
app.R                 shell (sticky header, toolbar, CSS tabs) + server wiring
R/utils_cardsort.R    pure analysis functions (read, validate, co-occurrence, similarity, distance, clustering, MDS)
R/mod_about.R         About page (intro, how it works, file format, readme)
R/mod_data.R          Data tab: import (drop zone, options), stats, raw data, sorts by participant
www/styles.css        custom CSS
tests/                testthat unit tests (`Rscript tests/testthat.R`)
```
