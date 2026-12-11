# mlb-player-valuation-tool


## Project Overview

- Predicts Wins Above Replacement (WAR) one, two, and three seasons into the future.
- Estimates free-agent Average Annual Value (AAV) using projected WAR and historical player performance.
- Develops separate models for hitters and pitchers.
- Integrates model predictions into an interactive Shiny application.


## Links

- [Interactive Shiny Application](https://01a2638b-e537-b09e-d9b4-65127b9c2fd9.share.connect.posit.cloud/)
- [YouTube Presentation](https://youtu.be/GqdjMfKS1mo)
- [Project Presentation](MLB_Eval_Project.pptx)

## Repository Contents

- `MLB_Evaluation.qmd` — Data preparation, exploratory analysis, model development, and evaluation.
- `MLB_Eval_Project.pptx` — Final project presentation.
- `app.R` — Shiny application source code.
- `app_data.rds` — Processed data and predictions for the application.
- `manifest.json` — Application deployment configuration.
- `.xlsx` files — Historical MLB free-agent contract data.

## Data Sources

- FanGraphs
- Cot's Baseball Contracts
- baseballr R package
