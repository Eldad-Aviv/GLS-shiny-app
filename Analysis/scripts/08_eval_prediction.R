# 08_eval_prediction.R
# Pearson and standardized logistic models for the combined interaction-quality figure.
# main.R supplies the project root and processed source file list.
# Required packages (install once, not automatically on every analysis run):
#   install.packages(c("ggplot2", "patchwork", "MASS", "dplyr", "scales"))
# Optional: ragg (TIFF/PNG export).
#
# Default panels:
#   a CANDOR: Pearson correlations for four survey outcomes
#   b Artwalk: Pearson correlations for four survey outcomes
#   c Artwalk: friendship odds ratios for average similarity (both methods)
#   d Switchboard: same-dialect odds ratios for average similarity (both methods)
# Convergence slopes are not loaded, analyzed, or plotted.
#
# Figure options, set before source() if needed:
#   prediction_figure_config <- list(shared_or_axis = TRUE)
# Defaults: stars use raw p values; correlation panels share a tight automatic
# axis; OR panels each fit their own 95% CIs on a labeled logarithmic axis.
# Optional correlation_xlim / odds_ratio_xlim must retain all CIs and the null.
# Balanced manuscript layout: export at 160 x 190 mm with uniform 9.5-pt text.
# All ten feature plots have the same physical height and row spacing. Insert
# the exported PNG/TIFF into Word at about 15.9-16 cm wide with its aspect ratio
# locked (height about 19 cm). The RStudio Plots pane can use other proportions.
# If main.R sets base_size, width_mm, or height_mm, update those overrides too.
# Any extra ggsave() call should also use width=160, height=190, units="mm".
#
# Statistical decisions:
# * Existing Fisher-transformed similarity measures are used unchanged.
# * Existing avg_survey_* fields take priority. Raw fallbacks reproduce the
#   original aggregation: CANDOR means across available rows within each dyad;
#   Artwalk averages of director/follower fields. Thus this script does NOT
#   alter the weighting of upstream survey averages.
# * Both methods use the same dyads within each feature/outcome comparison by
#   default. Set matched_methods=FALSE for the original pairwise deletion.
# * Friendship is modeled as Friends=1 versus Strangers=0; shared dialect as
#   same=1 versus different=0. Each univariable logistic model uses one
#   standardized predictor: OR is per +1 sample SD.
#   Odds ratios are estimated from dyad data, NOT converted from Cohen's d.
# * Logistic CIs are profile-likelihood intervals; primary p values are from
#   likelihood-ratio tests. Separation/failed fits are reported, not plotted as
#   ordinary finite estimates. No automatic estimator switching is performed.
# * All estimable effects are shown, including nonsignificant results. CIs are
#   pointwise. Exact unadjusted p values are exported.
# * Asterisks mark unadjusted p < .05, .01, and .001.
# * Method comparisons are descriptive: a significant result for only one
#   method is not itself evidence that the two methods differ significantly.
#
# Publication settings, checked 2026-10-26:
# BRM requires APA-style figures and recommends effect-size uncertainty:
# https://link.springer.com/journal/13428/submission-guidelines
# The chosen 160 x 190 mm layout uses embedded vector fonts, readable text,
# lowercase panel letters, and consistent line weights. These dimensions are
# a layout choice, not a BRM-specific mandate. TIFF is 1200 dpi; the figure
# title and full caption are separate from the artwork.
# https://support.springernature.com/en/support/solutions/articles/6000083109-artwork-submission-instructions
# https://link.springer.com/journal/209/submission-guidelines#Instructions%20for%20Authors_Artwork%20and%20Illustrations%20Guidelines
# R profile-likelihood documentation:
# https://stat.ethz.ch/R-manual/R-devel/library/stats/html/confint.html
# =============================================================================

# You can set prediction_figure_config <- list(...) in main.R before sourcing.
# Only the specified options override these defaults.
prediction_figure_results <- local({
  defaults <- list(
    project_root = getwd(),
    processed_files = NULL,
    figure_number = 2L,              # Set to its position in your manuscript.
    include_switchboard = TRUE,     # Panel d; FALSE produces only panels a-c.
    matched_methods = TRUE,
    correlation_xlim = NULL,        # Automatic shared zoom, retaining every CI.
    odds_ratio_xlim = NULL,         # Optional common OR limits, retaining every CI.
    shared_or_axis = FALSE,         # TRUE uses a common scale for panels c/d.
    min_n = 10L,
    min_per_group = 3L,
    confidence_level = 0.95,
    font_family = "sans",           # Cairo embeds the resolved sans-serif font.
    base_size = 9.5,                # One text size for every feature plot.
    width_mm = 160,
    height_mm = 190,                # Compact portrait layout, short of a full page.
    tiff_dpi = 1200L,
    png_dpi = 300L,                 # PNG is a review preview, not the master.
    formats = c("pdf", "eps", "tiff", "png"),
    require_embedded_fonts = TRUE
  )
  overrides <- if (exists("prediction_figure_config", inherits = TRUE)) {
    get("prediction_figure_config", inherits = TRUE)
  } else list()
  if (!is.list(overrides)) stop("prediction_figure_config must be a list.")
  unknown <- setdiff(names(overrides), names(defaults))
  if (length(unknown)) stop("Unknown configuration option(s): ", paste(unknown, collapse = ", "))
  cfg <- utils::modifyList(defaults, overrides)
  check_limits <- function(x, name, bounds) {
    if (is.null(x)) return(invisible(NULL))
    if (!is.numeric(x) || length(x) != 2 || any(!is.finite(x)) ||
        x[1] >= x[2] || x[1] < bounds[1] || x[2] > bounds[2]) {
      stop(name, " must be NULL or two increasing finite limits within ", paste(bounds, collapse = ", "), ".")
    }
  }
  check_limits(cfg$correlation_xlim, "correlation_xlim", c(-1, 1))
  check_limits(cfg$odds_ratio_xlim, "odds_ratio_xlim", c(.Machine$double.xmin, Inf))
  if (cfg$confidence_level <= 0 || cfg$confidence_level >= 1) stop("Invalid confidence_level.")
  if (cfg$base_size < 8 || cfg$base_size > 12) stop("Use base_size between 8 and 12 pt.")
  if (cfg$min_n < 4 || cfg$min_per_group < 1) stop("Invalid minimum sample size.")
  if (length(cfg$figure_number) != 1 || !is.finite(cfg$figure_number) ||
      cfg$figure_number < 1 || cfg$figure_number != as.integer(cfg$figure_number)) {
    stop("figure_number must be a positive integer.")
  }
  if (!length(cfg$formats) || any(!cfg$formats %in% c("pdf", "eps", "tiff", "png"))) {
    stop("formats must contain pdf, eps, tiff, and/or png.")
  }
  if (cfg$width_mm <= 0 || cfg$height_mm <= 0 || cfg$height_mm > 234) stop("Invalid figure dimensions.")
  if ("tiff" %in% cfg$formats && cfg$tiff_dpi < 1200) {
    warning("TIFF below the conservative 1200-dpi line-art setting; prefer the vector master.")
  }
  packages <- c("ggplot2", "patchwork", "MASS", "dplyr", "scales")
  missing_packages <- packages[!vapply(packages, requireNamespace, logical(1), quietly = TRUE)]
  if (length(missing_packages)) {
    stop("Install missing packages first: install.packages(c(",
         paste(sprintf('"%s"', missing_packages), collapse = ", "), "))")
  }
  if (utils::packageVersion("ggplot2") < "3.4.0") stop("ggplot2 >= 3.4.0 is required.")
  suppressPackageStartupMessages(library(ggplot2))
  suppressPackageStartupMessages(library(patchwork))
  # Loading MASS ensures confint.glm is available on R versions before 4.4.
  invisible(loadNamespace("MASS"))

  root <- normalizePath(cfg$project_root, mustWork = TRUE)
  fig_dir <- file.path(root, "figures")
  result_dir <- file.path(root, "data", "prediction_results")
  dir.create(fig_dir, recursive = TRUE, showWarnings = FALSE)
  dir.create(result_dir, recursive = TRUE, showWarnings = FALSE)
  stem <- paste0("Fig", cfg$figure_number)
  corpora <- c("CANDOR", "Artwalk", if (cfg$include_switchboard) "Switchboard")
  if (exists("target_corpora", inherits = TRUE)) {
    targets <- tolower(as.character(get("target_corpora", inherits = TRUE)))
    if (!all(tolower(corpora) %in% targets)) {
      stop("Include ", paste(corpora, collapse = ", "), " in target_corpora, or unset it for this analysis.")
    }
  }
  features <- c("Tokens", "Lemmas", "Syntax", "Semantics")
  suffixes <- c("token", "lemma", "pos", "glove")
  methods <- c("LLA/T2T", "GLS/C2C")
  metric_map <- data.frame(
    Feature = rep(features, 2), Method = rep(methods, each = 4),
    Metric = c(paste0("z_cosine_", suffixes, "_avg"), paste0("z_c2c_", suffixes)),
    stringsAsFactors = FALSE
  )
  colors <- c("LLA/T2T" = "#B35806", "GLS/C2C" = "#006A8E")
  shapes <- c("LLA/T2T" = 17, "GLS/C2C" = 16)
  audit <- list()
  inputs <- character()
  note <- function(corpus, item, detail) {
    audit[[length(audit) + 1L]] <<- data.frame(Corpus = corpus, Item = item,
                                             Detail = detail, stringsAsFactors = FALSE)
  }
  number <- function(x, label) {
    if (is.numeric(x)) return(as.numeric(x))
    text <- trimws(as.character(x))
    out <- suppressWarnings(as.numeric(text))
    invalid <- !is.na(text) & nzchar(text) & is.na(out)
    if (any(invalid)) stop("Nonnumeric values in ", label, ": ", paste(unique(text[invalid]), collapse = ", "))
    out
  }
  read_frame <- function(path) {
    if (!file.exists(path)) stop("Missing input: ", path)
    inputs <<- unique(c(inputs, path))
    x <- as.data.frame(readRDS(path), stringsAsFactors = FALSE)
    if (!"dyad_id" %in% names(x)) stop("dyad_id is absent in ", path)
    x$dyad_id <- trimws(as.character(x$dyad_id))
    if (anyNA(x$dyad_id) || any(!nzchar(x$dyad_id))) stop("Missing dyad IDs in ", path)
    x
  }
  unique_scores <- function(x, label) {
    if (anyDuplicated(x$dyad_id)) stop("Duplicate dyad IDs in ", label, "; expected one row per dyad.")
  }
  corpus_dir <- function(parent, corpus, required = TRUE) {
    paths <- list.dirs(file.path(root, parent), recursive = FALSE, full.names = TRUE)
    hit <- paths[tolower(basename(paths)) == tolower(corpus)]
    if (length(hit) > 1) stop("Ambiguous directory for ", corpus, " under ", parent)
    if (!length(hit)) {
      if (required) stop("Missing directory: ", file.path(root, parent, corpus))
      return(file.path(root, parent, corpus))
    }
    hit
  }
  one_value <- function(x, label) {
    x <- unique(x[!is.na(x)])
    if (is.character(x)) x <- x[nzchar(trimws(x))]
    if (length(x) > 1) stop("Conflicting values within a dyad: ", label)
    if (length(x)) x[1] else NA
  }
  friend_code <- function(x, label) {
    x <- tolower(trimws(as.character(x)))
    out <- rep(NA_real_, length(x))
    out[x %in% c("friend", "friends")] <- 1
    out[x %in% c("stranger", "strangers")] <- 0
    unknown <- unique(x[!is.na(x) & nzchar(x) & is.na(out)])
    if (length(unknown)) {
      warning(label, ": unrecognized relationship labels excluded: ", paste(unknown, collapse = ", "))
    }
    out
  }

  load_corpus <- function(corpus) {
    folder <- corpus_dir("data", corpus)
    t2t <- read_frame(file.path(folder, "t2t_scores.rds"))
    c2c <- read_frame(file.path(folder, "c2c_scores.rds"))
    unique_scores(t2t, paste(corpus, "T2T"))
    unique_scores(c2c, paste(corpus, "C2C"))
    ids <- t2t$dyad_id[t2t$dyad_id %in% c2c$dyad_id]
    if (!length(ids)) stop(corpus, ": no matching dyad IDs between T2T and C2C.")
    note(corpus, "joined_dyads", sprintf("T2T=%d; C2C=%d; shared=%d; unmatched T2T=%d; unmatched C2C=%d",
      nrow(t2t), nrow(c2c), length(ids), sum(!t2t$dyad_id %in% ids), sum(!c2c$dyad_id %in% ids)))
    if (length(ids) < nrow(t2t) || length(ids) < nrow(c2c)) {
      stop(corpus, ": unmatched dyad IDs. Regenerate matched score files.")
    }
    a <- t2t[match(ids, t2t$dyad_id), , drop = FALSE]
    b <- c2c[match(ids, c2c$dyad_id), , drop = FALSE]
    d <- data.frame(dyad_id = ids, stringsAsFactors = FALSE)
    for (m in metric_map$Metric) {
      source <- if (grepl("^z_c2c_", m)) b else a
      if (!m %in% names(source)) {
        d[[m]] <- NA_real_
        note(corpus, "missing_metric", m)
        warning(corpus, ": missing ", m, "; its panel row will be marked NE.")
      } else d[[m]] <- number(source[[m]], paste(corpus, m))
    }
    raw_folder <- file.path(corpus_dir("corpora", corpus, required = FALSE), "processed")
    raw_files <- list.files(raw_folder, pattern = "_clean\\.rds$", full.names = TRUE, ignore.case = TRUE)
    if (!is.null(cfg$processed_files)) raw_files <- cfg$processed_files[[corpus]]
    raw <- if (length(raw_files)) {
      pieces <- lapply(sort(raw_files,method="radix"),read_frame)
      if (anyDuplicated(unlist(lapply(pieces,function(p) unique(p$dyad_id)),use.names=FALSE)))
        stop("Repeated dyads across processed files for ",corpus)
      as.data.frame(dplyr::bind_rows(pieces))
    } else NULL
    raw_groups <- if (!is.null(raw)) split(seq_len(nrow(raw)), raw$dyad_id) else list()

    survey <- function(name) {
      column <- paste0("avg_survey_", name)
      if (column %in% names(a)) {
        note(corpus, paste0("survey_", name), if (corpus=="CANDOR" && !is.null(cfg$processed_files))
             "Pre-merge mean across nonmissing processed rows in stage 01" else "Existing T2T dyad average")
        return(number(a[[column]], column))
      }
      column <- paste0("survey_", name)
      if (is.null(raw) || !column %in% names(raw)) {
        note(corpus, paste0("survey_", name), "Missing; reported as not estimable")
        return(rep(NA_real_, length(ids)))
      }
      values <- number(raw[[column]], column)
      aggregate <- vapply(ids, function(id) {
        z <- values[raw_groups[[id]]]
        z <- z[is.finite(z)]
        if (!length(z)) return(NA_real_)
        if (corpus == "CANDOR") mean(z) else as.numeric(one_value(z, paste(id, column)))
      }, numeric(1))
      note(corpus, paste0("survey_", name), if (corpus == "CANDOR")
        "Raw fallback: mean across finite rows within dyad (legacy weighting)" else
        "Raw fallback: consistent dyad-level director/follower value")
      aggregate
    }

    if (corpus == "CANDOR") {
      d$how_enjoyable <- survey("how_enjoyable")
      d$in_common <- survey("in_common")
      d$conversationalist <- survey("conversationalist")
      d$Liking <- (survey("i_like_you") + survey("you_like_me")) / 2
      outcomes <- c(Enjoyment = "how_enjoyable", Commonality = "in_common",
                    Conversationalist = "conversationalist", Liking = "Liking")
    } else if (corpus == "Artwalk") {
      for (name in c("enjoyment", "comfort", "familiarity", "performance")) {
        # Both roles are required, preserving the old composite definition.
        d[[paste0(toupper(substr(name, 1, 1)), substring(name, 2))]] <-
          (survey(paste0(name, "_dir")) + survey(paste0(name, "_fol"))) / 2
      }
      cached <- if ("condition" %in% names(a)) friend_code(a$condition, "T2T condition") else rep(NA_real_, length(ids))
      raw_condition <- rep(NA_real_, length(ids))
      if (!is.null(raw) && "condition" %in% names(raw)) {
        codes <- friend_code(raw$condition, "Raw condition")
        raw_condition <- vapply(ids, function(id) {
          as.numeric(one_value(codes[raw_groups[[id]]], paste(id, "relationship condition")))
        }, numeric(1))
      }
      disagree <- is.finite(cached) & is.finite(raw_condition) & cached != raw_condition
      if (any(disagree)) stop("Artwalk condition labels disagree with processed data.")
      d$is_Friends <- ifelse(is.finite(raw_condition), raw_condition, cached)
      d$condition <- ifelse(is.na(d$is_Friends), NA_character_, ifelse(d$is_Friends == 1, "Friends", "Strangers"))
      note(corpus, "condition_source", sprintf("Processed labels preferred; conflicts=%d; cached fallbacks=%d; missing=%d",
        sum(disagree), sum(!is.finite(raw_condition) & is.finite(cached)), sum(is.na(d$is_Friends))))
      outcomes <- c(Enjoyment = "Enjoyment", Comfort = "Comfort", Familiarity = "Familiarity", "Task performance" = "Performance")
    } else {
      if (is.null(raw) || !all(c("speaker_id", "survey_dialect") %in% names(raw))) {
        stop("Switchboard requires speaker_id and survey_dialect in the processed file.")
      }
      d$is_same_dialect <- vapply(ids, function(id) {
        z <- raw[raw_groups[[id]], c("speaker_id", "survey_dialect"), drop = FALSE]
        z$speaker_id <- trimws(as.character(z$speaker_id))
        z$survey_dialect <- trimws(as.character(z$survey_dialect))
        if (anyNA(z$speaker_id) || any(!nzchar(z$speaker_id)) ||
            length(unique(z$speaker_id)) != 2) return(NA_real_)
        dialects <- vapply(split(z$survey_dialect, z$speaker_id), function(v) {
          as.character(one_value(v, paste(id, "speaker dialect")))
        }, character(1))
        if (anyNA(dialects) || any(!nzchar(dialects))) return(NA_real_)
        as.numeric(length(unique(dialects)) == 1)
      }, numeric(1))
      d$condition <- ifelse(is.na(d$is_same_dialect), NA_character_,
                            ifelse(d$is_same_dialect == 1, "Same dialect", "Different dialect"))
      outcomes <- character()
    }
    utils::write.csv(d, file.path(folder, paste0(tolower(corpus), "_results.csv")), row.names = FALSE, na = "")
    list(data = d, outcomes = outcomes)
  }
  datasets <- setNames(lapply(corpora,load_corpus),corpora)

  pearson <- function(x, y) {
    ok <- is.finite(x) & is.finite(y)
    x <- x[ok]; y <- y[ok]
    out <- data.frame(N = length(x), Correlation = NA_real_, CI_Low = NA_real_,
                      CI_High = NA_real_, P_Value = NA_real_, Status = "ok")
    if (length(x) < cfg$min_n) out$Status <- "insufficient_pairs"
    else if (stats::sd(x) == 0 || stats::sd(y) == 0) out$Status <- "zero_variance"
    else {
      test <- stats::cor.test(x, y, method = "pearson", alternative = "two.sided",
                              conf.level = cfg$confidence_level)
      out$Correlation <- unname(test$estimate)
      out$CI_Low <- test$conf.int[1]; out$CI_High <- test$conf.int[2]
      out$P_Value <- test$p.value
    }
    out
  }
  correlations <- list()
  for (corpus in c("CANDOR", "Artwalk")) {
    d <- datasets[[corpus]]$data
    outcomes <- datasets[[corpus]]$outcomes
    for (outcome in names(outcomes)) for (feature in features) {
      rows <- metric_map[metric_map$Feature == feature, , drop = FALSE]
      y <- d[[outcomes[[outcome]]]]
      shared <- is.finite(y)
      if (cfg$matched_methods) for (m in rows$Metric) shared <- shared & is.finite(d[[m]])
      for (i in seq_len(nrow(rows))) {
        m <- rows$Metric[i]
        correlations[[length(correlations) + 1L]] <- cbind(
          data.frame(Corpus = corpus, Outcome = outcome, Outcome_Variable = outcomes[[outcome]],
                     Feature = feature, Method = rows$Method[i], Metric = m,
                     N_Total = nrow(d), stringsAsFactors = FALSE),
          pearson(d[[m]][shared], y[shared]))
      }
    }
  }
  correlations <- do.call(rbind, correlations)

  capture_fit <- function(expr) {
    warnings <- character()
    value <- tryCatch(withCallingHandlers(expr, warning = function(w) {
      warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning")
    }), error = function(e) { warnings <<- c(warnings, conditionMessage(e)); NULL })
    list(value = value, warnings = paste(unique(warnings), collapse = " | "))
  }
  logit <- function(x, y) {
    ok <- is.finite(x) & is.finite(y)
    x <- x[ok]; y <- y[ok]
    out <- data.frame(N = length(y), N_Event = sum(y == 1), N_Reference = sum(y == 0),
      Predictor_Mean = if (length(x)) mean(x) else NA_real_,
      Predictor_SD = if (length(x) > 1) stats::sd(x) else NA_real_,
      Log_OR = NA_real_, SE_Log_OR = NA_real_, Odds_Ratio = NA_real_,
      CI_Low = NA_real_, CI_High = NA_real_, P_Value = NA_real_, P_Wald = NA_real_,
      CI_Method = "profile likelihood", P_Method = "likelihood-ratio test",
      Status = "ok", Diagnostics = "", stringsAsFactors = FALSE)
    if (length(y) < cfg$min_n) { out$Status <- "insufficient_pairs"; return(out) }
    if (any(!y %in% c(0, 1))) stop("Internal error: logistic outcome is not binary.")
    if (min(out$N_Event, out$N_Reference) < cfg$min_per_group) {
      out$Status <- "insufficient_group_count"; return(out)
    }
    if (!is.finite(out$Predictor_SD) || out$Predictor_SD == 0) {
      out$Status <- "zero_variance"; return(out)
    }
    z <- (x - out$Predictor_Mean) / out$Predictor_SD
    # Exact separation check for a model with intercept and one continuous x.
    if (max(z[y == 0]) <= min(z[y == 1]) || max(z[y == 1]) <= min(z[y == 0])) {
      out$Status <- "complete_or_quasi_separation"
      out$Diagnostics <- "A finite maximum-likelihood OR is not estimable; consider a prespecified penalized model."
      return(out)
    }
    fitted <- capture_fit(stats::glm(y ~ z, data = data.frame(y = y, z = z),
                                     family = stats::binomial(link = "logit")))
    fit <- fitted$value
    out$Diagnostics <- fitted$warnings
    if (is.null(fit) || !isTRUE(fit$converged)) { out$Status <- "fit_failed"; return(out) }
    coef_table <- summary(fit)$coefficients
    if (!"z" %in% rownames(coef_table) || any(!is.finite(coef_table["z", ]))) {
      out$Status <- "nonfinite_coefficient"; return(out)
    }
    ci <- capture_fit(suppressMessages(stats::confint(fit, parm = "z", level = cfg$confidence_level)))
    out$Diagnostics <- paste(Filter(nzchar, c(out$Diagnostics, ci$warnings)), collapse = " | ")
    if (is.null(ci$value) || length(ci$value) != 2 || any(!is.finite(ci$value))) {
      out$Status <- "profile_interval_failed"; return(out)
    }
    out$Log_OR <- unname(coef_table["z", "Estimate"])
    out$SE_Log_OR <- unname(coef_table["z", "Std. Error"])
    out$Odds_Ratio <- exp(out$Log_OR)
    out$CI_Low <- exp(ci$value[1]); out$CI_High <- exp(ci$value[2])
    out$P_Value <- stats::pchisq(max(0, fit$null.deviance - fit$deviance), df = 1, lower.tail = FALSE)
    out$P_Wald <- unname(coef_table["z", "Pr(>|z|)"])
    if (any(!is.finite(c(out$Odds_Ratio, out$CI_Low, out$CI_High))) || out$CI_Low <= 0) {
      out$Status <- "nonfinite_odds_ratio"
    }
    out
  }
  odds <- list()
  for (corpus in c("Artwalk", if (cfg$include_switchboard) "Switchboard")) {
    d <- datasets[[corpus]]$data
    outcome <- if (corpus == "Artwalk") "is_Friends" else "is_same_dialect"
    event <- if (corpus == "Artwalk") "Friends" else "Same dialect"
    reference <- if (corpus == "Artwalk") "Strangers" else "Different dialect"
    for (type in "Average similarity") {
      map <- metric_map
      for (feature in features) {
        rows <- map[map$Feature == feature, , drop = FALSE]
        y <- d[[outcome]]
        shared <- is.finite(y)
        if (cfg$matched_methods) for (m in rows$Metric) shared <- shared & is.finite(d[[m]])
        for (i in seq_len(nrow(rows))) {
          odds[[length(odds) + 1L]] <- cbind(
            data.frame(Corpus = corpus, Analysis = type, Outcome = outcome, Event = event,
                       Reference = reference, Feature = feature, Method = rows$Method[i],
                       Metric = rows$Metric[i], N_Total = nrow(d), stringsAsFactors = FALSE),
            logit(d[[rows$Metric[i]]][shared], y[shared]))
        }
      }
    }
  }
  odds <- do.call(rbind, odds)
  add_significance <- function(d) {
    d$P_Exact <- vapply(d$P_Value, function(p) if (!is.finite(p)) "NA" else
      if (p == 0) "<2.225074e-308 (numerical underflow)" else format(p, digits = 8, scientific = NA), character(1))
    d$P_For_Figure <- d$P_Value
    d$Significance_Basis <- "raw"
    p <- d$P_For_Figure
    d$Significance <- ifelse(!is.finite(p), "", ifelse(p < .001, "***",
      ifelse(p < .01, "**", ifelse(p < .05, "*", ""))))
    d
  }
  correlations <- add_significance(correlations)
  odds <- add_significance(odds)
  utils::write.csv(correlations, file.path(result_dir, "interaction_quality_correlations.csv"), row.names = FALSE, na = "")
  utils::write.csv(odds, file.path(result_dir, "condition_odds_ratios.csv"), row.names = FALSE, na = "")
  utils::write.csv(do.call(rbind, audit), file.path(result_dir, "input_audit.csv"), row.names = FALSE, na = "")
  manifest <- data.frame(Path = inputs, Bytes = file.info(inputs)$size,
    Modified = as.character(file.info(inputs)$mtime), MD5 = unname(tools::md5sum(inputs)), stringsAsFactors = FALSE)
  utils::write.csv(manifest, file.path(result_dir, "input_manifest.csv"), row.names = FALSE)
  bad_n <- sum(correlations$Status != "ok") + sum(odds$Status != "ok")
  if (bad_n) warning(bad_n, " effect(s) not estimable; shown as NE. Inspect Status/Diagnostics in the CSVs.")
  if (any(nzchar(odds$Diagnostics))) warning("Logistic diagnostics were recorded; review condition_odds_ratios.csv.")

  # ---- Figure ---------------------------------------------------------------
  # Every feature plot uses the same typography, geometry, and heading style.
  # Arrange the eight correlation subplots and two OR plots in five equal
  # rows. This allocates height to data regions rather than to whole groups
  # containing different numbers of subplots and fixed-height headings.
  title_size <- cfg$base_size + 1
  note_size <- max(8, cfg$base_size - 1)
  point_size <- 2.2
  ci_linewidth <- 0.45
  base_theme <- theme_classic(base_size = cfg$base_size, base_family = cfg$font_family) +
    theme(text = element_text(color = "black"),
      axis.text = element_text(color = "black", size = cfg$base_size),
      axis.title = element_text(size = cfg$base_size),
      axis.title.x = element_text(margin = margin(t = 4)),
      axis.line = element_line(linewidth = 0.3, color = "black"),
      axis.ticks = element_line(linewidth = 0.3),
      axis.ticks.length = grid::unit(1.2, "mm"),
      panel.grid.major.x = element_line(color = "grey88", linewidth = 0.15),
      strip.background = element_rect(fill = "grey95", color = NA),
      strip.text = element_text(size = cfg$base_size, face = "bold", lineheight = .95,
        margin = margin(2, 2, 2, 2)),
      panel.spacing.y = grid::unit(2, "mm"),
      plot.title.position = "plot",
      plot.title = element_text(size = title_size, face = "bold", hjust = 0, margin = margin(b = 4)),
      plot.margin = margin(4, 6, 3, 3),
      legend.position = "bottom", legend.title = element_blank(),
      legend.text = element_text(size = cfg$base_size),
      legend.key.width = grid::unit(5, "mm"), legend.key.height = grid::unit(4, "mm"))
  method_scales <- function() list(
    scale_color_manual(values = colors, limits = methods, drop = FALSE, name = NULL),
    scale_shape_manual(values = shapes, limits = methods, drop = FALSE, name = NULL),
    guides(color = guide_legend(override.aes = list(linewidth = ci_linewidth, size = point_size))))
  plot_ready <- function(d) {
    d$Method <- factor(d$Method, levels = methods)
    d$Feature <- factor(d$Feature, levels = features)
    # Explicit offsets avoid dodge/orientation differences across ggplot versions.
    d$Y <- 5 - match(as.character(d$Feature), features) +
      ifelse(as.character(d$Method) == "LLA/T2T", 0.2, -0.2)
    d
  }
  n_label <- function(n) {
    if (length(unique(n)) == 1) paste0("n = ", unique(n)) else paste0("n = ", min(n), "-", max(n))
  }
  # Zoom to the observed CIs plus the null, with room for significance marks.
  # Keeping every interval avoids making uncertain effects look more precise.
  tight_axis <- function(d, log_scale = FALSE, requested = NULL) {
    null <- if (log_scale) 1 else 0
    transform <- if (log_scale) log10 else identity
    inverse <- if (log_scale) function(x) 10^x else identity
    good <- d$Status == "ok"
    values <- c(null, d$CI_Low[good], d$CI_High[good])
    values <- values[is.finite(values)]
    observed <- range(values)
    if (!is.null(requested)) {
      if (requested[1] > observed[1] || requested[2] < observed[2]) {
        stop("Requested ", if (log_scale) "OR" else "correlation",
             " limits would hide a confidence interval or the null. Widen the limits or use NULL.")
      }
      limits <- requested
    } else {
      span <- range(transform(values))
      if (diff(span) < 0.05) span <- mean(span) + c(-.025, .025)
      # Extra room on the right is for stars, not unobserved effects.
      limits <- inverse(span + c(-.035, .14) * diff(span))
      if (!log_scale) limits <- pmax(-1, pmin(1, limits))
    }
    breaks <- if (log_scale) scales::log_breaks(n = 5)(limits) else pretty(limits, n = 5)
    breaks <- sort(unique(c(null, breaks[breaks >= limits[1] & breaks <= limits[2]])))
    # A broad logarithmic range should still have a useful tick below OR = 1.
    if (log_scale && limits[1] < 1 && !any(breaks < 1)) {
      below <- as.vector(outer(c(1, 2, 3, 5, 7), 10^seq(floor(log10(limits[1])), 0)))
      below <- below[below >= limits[1] & below < 1]
      if (!length(below)) below <- pretty(c(limits[1], 1), n = 4)
      below <- below[below >= limits[1] & below < 1]
      if (length(below)) breaks <- sort(c(breaks,
        below[which.min(abs(log(below) - log(limits[1]) / 2))]))
    }
    list(limits = limits, breaks = breaks, transformed = transform(limits))
  }
  add_star_positions <- function(d, axis, log_scale = FALSE) {
    transform <- if (log_scale) log10 else identity
    inverse <- if (log_scale) function(x) 10^x else identity
    span <- diff(axis$transformed)
    right <- transform(d$CI_High) + .025 * span
    # Near an axis boundary, put the mark to the left of the interval instead.
    use_left <- right + .08 * span > axis$transformed[2]
    d$Star_X <- inverse(ifelse(use_left, transform(d$CI_Low) - .025 * span, right))
    d$Star_Hjust <- ifelse(use_left, 1, 0)
    d
  }
  star_layer <- function(d, font_size = cfg$base_size) {
    geom_text(data = d[nzchar(d$Significance), , drop = FALSE],
      aes(x = Star_X, y = Y, label = Significance, hjust = Star_Hjust),
      vjust = .35, size = font_size / 2.845, fontface = "bold",
      family = cfg$font_family, show.legend = FALSE)
  }
  r_labels <- function(x) {
    out <- formatC(x, format = "f", digits = 2)
    out <- sub("0+$", "", out)
    out <- sub("\\.$", "", out)
    out <- sub("^(-?)0\\.", "\\1.", out)
    out[abs(x) < 1e-10] <- "0"
    out
  }
  corpus_labels <- c(
    Artwalk = "Artwalk (Instructed-Navigation)",
    CANDOR = "CANDOR (Naturalistic Conversation)",
    Switchboard = "Switchboard (Topic-Guided)"
  )
  correlation_axis <- tight_axis(correlations, requested = cfg$correlation_xlim)
  corr_subplot <- function(corpus, outcome, letter = NULL, show_x_axis = FALSE) {
    d <- plot_ready(correlations[correlations$Corpus == corpus &
                                  correlations$Outcome == outcome, , drop = FALSE])
    d$Heading <- paste0(outcome, "\n(", n_label(d$N), ")")
    valid <- add_star_positions(d[d$Status == "ok", , drop = FALSE], correlation_axis)
    invalid <- d[d$Status != "ok", , drop = FALSE]
    p <- ggplot(d, aes(color = Method, shape = Method)) +
      geom_vline(xintercept = 0, linewidth = 0.35, linetype = "dashed", color = "grey40") +
      geom_segment(data = valid, aes(x = CI_Low, xend = CI_High, y = Y, yend = Y), linewidth = ci_linewidth) +
      geom_point(data = valid, aes(x = Correlation, y = Y), size = point_size) +
      star_layer(valid) +
      geom_text(data = invalid, aes(x = 0, y = Y, label = "NE"), size = cfg$base_size / 2.845,
                family = cfg$font_family, show.legend = FALSE) +
      facet_wrap(~Heading, ncol = 1) +
      scale_x_continuous(limits = correlation_axis$limits, breaks = correlation_axis$breaks,
                         labels = r_labels, expand = c(0, 0)) +
      scale_y_continuous(breaks = 4:1, labels = features, limits = c(0.5, 4.5), expand = c(0, 0)) +
      method_scales() + base_theme +
      labs(title = if (!is.null(letter)) paste0(letter, "  ", corpus_labels[[corpus]]) else NULL,
           x = expression(Pearson~italic(r)), y = NULL)
    # The four outcomes within each corpus share one x scale; display its
    # labels below the fourth outcome to keep the figure compact.
    if (!show_x_axis) p <- p + theme(axis.text.x = element_blank(),
      axis.ticks.x = element_blank(), axis.line.x = element_blank(),
      axis.title.x = element_blank())
    p
  }
  # Independent OR scales improve resolution when the two corpora have very
  # different precision. Set shared_or_axis=TRUE to compare on identical axes.
  or_axes <- setNames(lapply(unique(odds$Corpus), function(corpus) {
    d <- if (cfg$shared_or_axis || !is.null(cfg$odds_ratio_xlim)) odds else
      odds[odds$Corpus == corpus, , drop = FALSE]
    tight_axis(d, log_scale = TRUE, requested = cfg$odds_ratio_xlim)
  }), unique(odds$Corpus))
  or_panel <- function(corpus, letter) {
    d <- plot_ready(odds[odds$Corpus == corpus, , drop = FALSE])
    axis <- or_axes[[corpus]]
    contrast <- if (corpus == "Artwalk") "Friends vs. strangers" else "Same vs. different dialect"
    d$Heading <- paste0(contrast, "\n(", n_label(d$N), ")")
    valid <- add_star_positions(d[d$Status == "ok", , drop = FALSE], axis, log_scale = TRUE)
    invalid <- d[d$Status != "ok", , drop = FALSE]
    ggplot(d, aes(color = Method, shape = Method)) +
      geom_vline(xintercept = 1, linewidth = 0.35, linetype = "dashed", color = "grey40") +
      geom_segment(data = valid, aes(x = CI_Low, xend = CI_High, y = Y, yend = Y), linewidth = ci_linewidth) +
      geom_point(data = valid, aes(x = Odds_Ratio, y = Y), size = point_size) +
      star_layer(valid) +
      geom_text(data = invalid, aes(x = 1, y = Y, label = "NE"), size = cfg$base_size / 2.845,
                family = cfg$font_family, show.legend = FALSE) +
      facet_wrap(~Heading, ncol = 1) +
      scale_x_log10(limits = axis$limits, breaks = axis$breaks,
                    labels = function(x) format(x, digits = 3, trim = TRUE), expand = c(0, 0)) +
      scale_y_continuous(breaks = 4:1, labels = features, limits = c(0.5, 4.5), expand = c(0, 0)) +
      method_scales() + base_theme +
      labs(title = paste0(letter, "  ", corpus_labels[[corpus]]),
           x = expression("Odds ratio per 1 " * italic(SD) * " (log scale)"), y = NULL)
  }
  # Build one flat grid, not a four-facet plot above a one-facet plot.
  # Patchwork then gives each plotting area one identical "null" height.
  # The a/b labels span the top four rows conceptually; c/d label row five.
  candor_outcomes <- names(datasets$CANDOR$outcomes)
  artwalk_outcomes <- names(datasets$Artwalk$outcomes)
  panels <- list()
  for (i in seq_along(candor_outcomes)) {
    panels <- c(panels, list(
      corr_subplot("CANDOR", candor_outcomes[i], if (i == 1L) "a" else NULL,
                   show_x_axis = i == length(candor_outcomes)),
      corr_subplot("Artwalk", artwalk_outcomes[i], if (i == 1L) "b" else NULL,
                   show_x_axis = i == length(artwalk_outcomes))))
  }
  panels <- c(panels, list(or_panel("Artwalk", "c"),
    if (cfg$include_switchboard) or_panel("Switchboard", "d") else plot_spacer()))
  # Show the significance thresholds on standalone exports.
  probability_label <-
    expression("*"~italic(p)<".05"*","~~"**"~italic(p)<".01"*","~~"***"~italic(p)<".001"~~"(unadjusted)")
  scale_note <- if (!cfg$include_switchboard) "Correlation panels share a zoomed axis. The OR panel uses a log scale." else if (!cfg$shared_or_axis && is.null(cfg$odds_ratio_xlim))
    "Correlation panels share a zoomed axis; odds-ratio panels use different log-scale ranges." else
    "Correlation panels share a zoomed axis; odds-ratio panels share a log-scale range."
  figure <- (wrap_plots(panels, ncol = 2, byrow = TRUE,
                       heights = rep(1, length(candor_outcomes) + 1L), guides = "collect") +
    plot_annotation(caption = probability_label,
      theme = theme(plot.caption = element_text(size = note_size, family = cfg$font_family,
        hjust = 0, margin = margin(t = 3)), plot.margin = margin(3, 3, 3, 3)))) &
    theme(legend.position = "bottom", legend.box.margin = margin(0, 0, 1, 0))

  # ---- Export ---------------------------------------------------------------
  if (any(cfg$formats %in% c("pdf", "eps")) && !capabilities("cairo") && cfg$require_embedded_fonts) {
    stop("Cairo graphics are required for embedded vector fonts. Install/use a Cairo-enabled R build, ",
         "or export TIFF only via prediction_figure_config$formats. Numeric results were saved.")
  }
  width_in <- cfg$width_mm / 25.4; height_in <- cfg$height_mm / 25.4
  export <- function(format) {
    path <- file.path(fig_dir, paste0(stem, ".", format))
    if (format == "pdf") {
      if (capabilities("cairo")) grDevices::cairo_pdf(path, width = width_in, height = height_in,
        family = cfg$font_family, pointsize = cfg$base_size, fallback_resolution = cfg$tiff_dpi)
      else {
        warning("PDF fonts are not embedded; this fallback is for review only.")
        grDevices::pdf(path, width = width_in, height = height_in, family = "Helvetica", useDingbats = FALSE)
      }
    } else if (format == "eps") {
      if (capabilities("cairo")) grDevices::cairo_ps(path, width = width_in, height = height_in,
        family = cfg$font_family, pointsize = cfg$base_size, onefile = FALSE, fallback_resolution = cfg$tiff_dpi)
      else {
        warning("EPS fonts are not embedded; this fallback is for review only.")
        grDevices::postscript(path, width = width_in, height = height_in, family = "Helvetica",
          horizontal = FALSE, onefile = FALSE, paper = "special", colormodel = "srgb")
      }
    } else if (format == "tiff") {
      if (requireNamespace("ragg", quietly = TRUE)) {
        ragg::agg_tiff(path, width = cfg$width_mm, height = cfg$height_mm, units = "mm",
                       res = cfg$tiff_dpi, compression = "lzw", background = "white")
      } else grDevices::tiff(path, width = cfg$width_mm, height = cfg$height_mm, units = "mm",
        res = cfg$tiff_dpi, compression = "lzw", type = if (capabilities("cairo")) "cairo" else getOption("bitmapType"),
        bg = "white", pointsize = cfg$base_size)
    } else {
      if (requireNamespace("ragg", quietly = TRUE)) {
        ragg::agg_png(path, width = cfg$width_mm, height = cfg$height_mm, units = "mm",
                      res = cfg$png_dpi, background = "white")
      } else grDevices::png(path, width = cfg$width_mm, height = cfg$height_mm, units = "mm",
        res = cfg$png_dpi, type = if (capabilities("cairo")) "cairo" else getOption("bitmapType"),
        bg = "white", pointsize = cfg$base_size)
    }
    on.exit(grDevices::dev.off(), add = TRUE)
    print(figure)
    path
  }
  output_paths <- vapply(unique(cfg$formats), export, character(1))
  conf_pct <- format(100 * cfg$confidence_level, trim = TRUE)
  significance_note <- "* p < .05. ** p < .01. *** p < .001. Asterisks use unadjusted p values. "
  note_text <- paste0(
    "Note. Panels a and b show Pearson correlations between Fisher-transformed linguistic similarity and dyad-level self-reports. ",
    "Panel c shows Artwalk friendship odds ratios (Friends = 1; Strangers = 0). ",
    if (cfg$include_switchboard) "Panel d shows Switchboard same-dialect odds ratios (same dialect = 1; different dialect = 0). " else "",
    "Condition models are separate univariable logistic regressions for each average-similarity feature and method; convergence slopes are excluded. ",
    "Points denote estimates and horizontal lines denote ", conf_pct, "% pointwise confidence intervals; ",
    "correlation intervals use Fisher's transformation and odds-ratio intervals use profile likelihood. ",
    "Odds ratios represent a one-SD increase in the predictor, standardized within the model's analysis sample. ",
    "Values above 1 indicate higher odds of the event, and values below 1 indicate lower odds. ",
    scale_note, " All confidence intervals and null values remain visible. ",
    "Dashed reference lines indicate r = 0 or OR = 1. Triangles denote Local Linguistic Alignment (LLA/T2T); ",
    "circles denote Global Linguistic Similarity (GLS/C2C). Syntax uses POS features; semantics uses GloVe. ",
    "Sample sizes are dyads; ranges indicate variation across features. ",
    if (cfg$matched_methods) "Both methods use identical complete cases within each feature/outcome comparison. " else
      "Each estimate uses its own available complete cases; sample sizes may differ between methods. ",
    "Self-report composites preserve the upstream aggregation and require both component ratings. ",
    "CIs are pointwise. All estimable results are displayed regardless of significance. ",
    significance_note,
    "Correlation p values are two-sided; odds-ratio p values are from likelihood-ratio tests. ",
    "Exact unadjusted p values are supplied in the accompanying CSV files. ",
    "NE denotes a nonestimable effect; its reason is recorded in the results table. ",
    "These are in-sample associations, not cross-validated prediction or tests of differences between methods.")
  writeLines(c(paste0("Figure ", cfg$figure_number),
    "Linguistic Similarity in Relation to Interaction Quality and Social Characteristics", "", note_text),
    file.path(fig_dir, paste0(stem, "_caption.txt")))
  # Paste this version into the manuscript with the number bold, title italic,
  # and the note below the artwork. Keep titles/captions out of the figure image.
  apa_note <- sub("^Note\\. ", "*Note.* ", note_text)
  apa_note <- gsub("p values", "*p* values", apa_note, fixed = TRUE)
  apa_note <- gsub("p <", "*p* <", apa_note, fixed = TRUE)
  apa_note <- gsub("r =", "*r* =", apa_note, fixed = TRUE)
  apa_note <- gsub("OR =", "*OR* =", apa_note, fixed = TRUE)
  apa_note <- gsub("one-SD", "one-*SD*", apa_note, fixed = TRUE)
  # Escape probability asterisks so Markdown does not treat them as emphasis.
  apa_note <- gsub("* *p* < .05. ** *p* < .01. *** *p* < .001.",
    "\\* *p* < .05. \\*\\* *p* < .01. \\*\\*\\* *p* < .001.", apa_note, fixed = TRUE)
  writeLines(c(paste0("**Figure ", cfg$figure_number, "**"), "",
    "*Linguistic Similarity in Relation to Interaction Quality and Social Characteristics*", "", apa_note),
    file.path(fig_dir, paste0(stem, "_caption.md")))
  writeLines(c(
    paste0("Alt text: ", if (cfg$include_switchboard) "Four" else "Three",
      " panels compare local and global linguistic measures. The upper two panels show four survey outcomes per corpus, with paired method estimates and confidence intervals for tokens, lemmas, syntax, and semantics. Panel c shows friendship odds ratios for average similarity in Artwalk. ",
      if (cfg$include_switchboard) "Panel d shows odds ratios for shared dialect in Switchboard, using both methods. " else "",
      "Dashed lines indicate no association. Asterisks identify statistically significant estimates, with thresholds stated below the figure. ",
      scale_note, " Exact numerical estimates and p values are in the accompanying accessible CSV tables.")),
    file.path(fig_dir, paste0(stem, "_alt_text.txt")))
  saveRDS(list(config = cfg, correlations = correlations, odds_ratios = odds,
               axes = list(correlations = correlation_axis, odds_ratios = or_axes),
               input_manifest = manifest), file.path(result_dir, "prediction_figure_results.rds"))
  writeLines(capture.output(utils::sessionInfo()), file.path(result_dir, "sessionInfo.txt"))
  writeLines(c(
    "Check the input audit for the rating source and dyad matches.",
    "Review input_audit.csv, especially recovered condition labels and any raw survey fallbacks.",
    "The default matching of complete cases may change results when either method has missing scores.",
    "The pipeline averages available CANDOR ratings across processed rows before filtering and merging turns.",
    "Use the separate caption in the manuscript; set figure_number to match its first citation. The PNG is a review preview.",
    "Balanced Word layout: insert the exported PNG/TIFF at about 15.9-16 cm wide and lock the aspect ratio (height about 18.9-19 cm). The default export is 160 x 190 mm with uniform 9.5-pt labels/headings and 10.5-pt panel titles.",
    "All ten four-feature plotting areas have equal heights and widths, identical feature-row spacing, marker sizes, CI line weights, and heading styles. Panels a/b comprise the top four rows; panels c/d form the fifth row.",
    "Use the exported file to judge layout; the RStudio Plots pane can redraw the same figure with different proportions. Update any main.R overrides of base_size, width_mm, and height_mm to use the new defaults.",
    "If using an additional ggsave() call, update it to width=160, height=190, units='mm', or read the dimensions from prediction_figure_results$config.",
    "Default panels: a CANDOR correlations; b Artwalk correlations; c Artwalk friendship ORs; d Switchboard same-dialect ORs. No convergence slopes are analyzed.",
    "Switchboard requires data/Switchboard/t2t_scores.rds, c2c_scores.rds, and corpora/Switchboard/processed/switchboard_clean.rds with speaker_id and survey_dialect. Include Switchboard in target_corpora.",
    "Asterisks use unadjusted p values for both correlations and odds ratios.",
    "Correlation panels share tight automatic limits. OR panels have independent log scales by default; set shared_or_axis=TRUE for identical ranges.",
    "Optional correlation_xlim and odds_ratio_xlim retain all confidence intervals and the null; the script stops if a supplied limit would hide them.",
    "Use the .md caption for APA 7 bold figure number, italic title, and italic statistical symbols; the .txt caption is a plain-text alternative.",
    "Vector PDF/EPS use embedded Cairo fonts; TIFF is an RGB, LZW-compressed 1200-dpi master by default.",
    "BRM requires APA-style figures. The compact 160 x 190 mm export is a layout choice, not a BRM-specific sizing rule.",
    "Recheck the journal's production instructions at submission; figure formatting alone cannot establish manuscript-wide compliance.",
    "BRM: https://link.springer.com/journal/13428/submission-guidelines"),
    file.path(result_dir, "README.txt"))
  message("\nSaved one combined figure: ", paste(output_paths, collapse = ", "))
  message("Exact statistics and audit: ", result_dir)
  message("Caption: ", file.path(fig_dir, paste0(stem, "_caption.txt")))
  message("Export size: ", cfg$width_mm, " x ", cfg$height_mm, " mm; main text: ", cfg$base_size,
          " pt. For Word, use the exported image at about 16 cm wide with its aspect ratio locked.")
  if (interactive()) print(figure)
  invisible(list(figure = figure, correlations = correlations, odds_ratios = odds,
                 axes = list(correlations = correlation_axis, odds_ratios = or_axes),
                 config = cfg, output_paths = output_paths, datasets = datasets))
})
