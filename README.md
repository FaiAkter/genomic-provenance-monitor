# Provenance Monitor for Genomic Data with R Shiny

This repository contains a complete solution for **Assignment 3 – Developing a Provenance Monitor for Genomic Data with R Shiny**.

## What the project does

The app reads 100 nested JSON-LD provenance records, stores them in MongoDB, and turns them into an interactive dashboard for laboratory managers. It supports:

- **System Health:** flags failed SHA256 and Seqfu integrity checks
- **Efficiency:** compares execution nodes by average runtime
- **Throughput:** measures how much data is sent to long-term storage in GB
- **Traceability:** clicking a row in the table shows the full JSON-LD provenance schema

## Project structure

- `app.R` – Shiny dashboard
- `scripts/01_seed_mongodb.R` – imports all JSON files into MongoDB
- `scripts/00_generate_demo_json.R` – generates 100 demo JSON files if needed
- `data/provenance_logs/` – sample JSON-LD logs
- `report_assignment3.pdf` – short written report
- `report_assignment3.docx` – editable source report

## Required R packages

```r
install.packages(c(
  "shiny", "shinydashboard", "DT", "dplyr", "purrr", "stringr",
  "jsonlite", "mongolite", "lubridate", "ggplot2", "scales", "fs"
))
```

## MongoDB setup

Start MongoDB locally, then optionally define environment variables:

```bash
export MONGO_URL="mongodb://localhost"
export MONGO_DB="genomic_provenance"
export MONGO_COLLECTION="activity_logs"
```

## Load the data into MongoDB

From the project root:

```bash
Rscript scripts/01_seed_mongodb.R
```

If you need to regenerate the 100 demo logs first:

```bash
Rscript scripts/00_generate_demo_json.R
```

## Run the dashboard

```bash
R -e "shiny::runApp('.')"
```

## Notes

- The MongoDB collection stores each provenance record as a JSON document string plus import metadata.
- The app parses the nested JSON-LD structure reactively and extracts the metrics needed for monitoring.
- The selected row in the interactive table is linked to a full JSON-LD viewer panel.

## Suggested Git workflow

```bash
git init
git add .
git commit -m "Add genomic provenance Shiny dashboard"
git branch -M main
git remote add origin <your-github-repo-url>
git push -u origin main
```