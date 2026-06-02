# Install necessary packages

if (!require("renv")) install.packages("renv")
if (!require("here")) install.packages("here")
if (!require("usethis")) install.packages("usethis")

# Initialize renv

renv::init()

# Create directory structure

dirs <- c(
  "data/raw",
  "data/processed", 
  "scripts",
  "outputs/figures",
  "outputs/tables"
)
sapply(dirs, dir.create, recursive = TRUE, showWarnings = FALSE)

# Create .gitignore

writeLines(c(
  "data/raw/",
  "data/processed/", 
  "renv/library/",
  ".Rhistory",
  ".RData"
), ".gitignore")

# Create README

writeLines(c(
  "# Project Name",
  "",
  "## Setup Instructions",
  "1. Open the project in Rstudio/Positron",
  "2. Run renv::restore() to restore the package environment", 
  "3. Run scripts in the scripts/ folder in order",
  "4. Run quarto render reports/analysis_report.qmd to generate the report"
), "README.md")

# Initialize Git

usethis::use_git()

# message("Project structure initialized! View the directory structure in the Positron Files panel")