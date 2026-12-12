# REPRODUCE EVERY RESULT IN THE PROJECT
# Open finalproj_139.Rproj in RStudio, then run: source("run_all.R")
# All data are already in data/. Nothing is downloaded.
# Every table and figure in outputs/ is rebuilt, then the notebooks are rendered.

# 1. CHECK PACKAGES ---------------------------------------------------------
packages <- c("dplyr", "tidyr", "ggplot2", "scales", "car", "lme4", "rmarkdown", "knitr", "sandwich", "lmtest")
missing <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) {
  stop("Install these packages first:\ninstall.packages(c(",
       paste0('"', missing, '"', collapse = ", "), "))", call. = FALSE)
}

# 2. RUN THE ANALYSIS SCRIPTS IN ORDER ---------------------------------------
# Each script runs in a fresh environment so they cannot interfere.
scripts <- c(
  "scripts/01_eda_simple.R",            # economic data, summaries, missingness
  "scripts/02_conflict_prediction.R",   # onset panel, onset rates, preliminary models
  "scripts/03_improve_graphs.R",        # EDA figures and bootstrap onset-rate intervals
  "scripts/04_vdem_clean.R",            # V-Dem cleaning and merge
  "scripts/05_conflict_history_eda.R",  # panel for the growth-during-conflict analysis
  "scripts/06_hypothesis3.R",           # Hypothesis 3: out-of-sample prediction
  "scripts/07_hypothesis1.R"            # OLS and diagnostics
)
for (script in scripts) {
  message("\n=== Running ", script, " ===")
  source(script, local = new.env())
}

# 3. RENDER THE NOTEBOOKS ----------------------------------------------------
# PDF output needs LaTeX. If it is missing, run: install.packages("tinytex"); tinytex::install_tinytex()
notebooks <- c("notebooks/logistic_model.Rmd",  # Hypothesis 2: logistic models
               "notebooks/report.Rmd")          # exploratory data analysis report
for (notebook in notebooks) {
  message("\n=== Rendering ", notebook, " ===")
  rmarkdown::render(notebook, output_format = "pdf_document", envir = new.env(), quiet = TRUE)
}

message("\nDone. Tables and figures are in outputs/, and rendered PDFs are in notebooks/.")
