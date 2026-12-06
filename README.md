# Card Sort Analyser

A Shiny app for analysing open card sort results: summary stats, a card similarity matrix and hierarchical clustering.

## Run

- In VS Code, open `app.R` and click the **Run Shiny App** button (Posit Shiny extension), or
- in an R terminal: `shiny::runApp()`

## Input format

A CSV or Excel file in long format, one row per card placement:

| participant | card           | category  |
|-------------|----------------|-----------|
| P1          | Housing        | Living    |
| P1          | Tuition fees   | Money     |

See `data/sample_cardsort.csv`.

## Structure

```
app.R                 UI + server wiring
R/utils_cardsort.R    pure analysis functions (read, validate, similarity, clustering)
R/mod_data.R          upload / sample-data module
R/mod_overview.R      summary value boxes + raw table
R/mod_similarity.R    heatmap + dendrogram
www/styles.css        custom CSS
tests/                testthat unit tests (`Rscript tests/testthat.R`)
```
