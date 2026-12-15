# Global Linguistic Similarity | Reproduce the study
# Open GLS.Rproj, put the four *_clean.rds files in input/ and click Source.

local({
  # Study settings
  corpora <- c("Artwalk", "CANDOR", "Switchboard", "LF_Podcast")
  min_words <- 2
  pseudo_dyads <- 1000
  bootstrap_draws <- 1000
  seed <- 42

  # Analysis order
  steps <- c(
    "01_data_cleaning.R",
    "02_nlp_annotation.R",
    "03_feature_extraction.R",
    "04_measure_T2T.R",
    "05_measure_C2C.R",
    "06_measure_baseline.R",
    "07_eval_baselines.R",
    "08_eval_prediction.R",
    "09_eval_conditions.R",
    "10_vis_baseline.R"
  )

  # Run from RStudio or the command line.
  paths <- c(unlist(lapply(sys.frames(), function(f) f$ofile)),
             gsub("~+~", " ", sub("^--file=", "", commandArgs(FALSE)), fixed = TRUE), "main.R")
  root <- dirname(normalizePath(paths[basename(paths) == "main.R"][1], winslash = "/"))
  source(file.path(root, "scripts", "setup.R"), local = TRUE)
  run_study(root, steps, corpora, min_words, pseudo_dyads, bootstrap_draws, seed)
})
