# NFL Points Scored Over Expected

This project builds a drive-level model of NFL scoring using regular-season
`nflfastR` play-by-play data. It estimates:

- the probability of an offensive touchdown;
- the probability of a field-goal attempt;
- the probability of making a field goal; and
- offense, defense, and net points over expected by team and season.

## Run

Use R 4.5.2 (the R 4.6.2 `jsonlite.dll` installation in this environment is
blocked by Application Control). Install R packages and render the notebook:

```r
install.packages(c("data.table", "nflfastR", "rmarkdown"))
rmarkdown::render("PSOE.Rmd")
```

The analysis defaults to the 2023-2025 regular seasons and can be changed in
the `run_drive_scoring_analysis()` call in the R Markdown file.

The reusable data, model, and team-summary pipeline lives in
`R/drive_scoring.R`.
