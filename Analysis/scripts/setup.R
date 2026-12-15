# Internal setup and execution. Reviewers start the study with main.R.
# The Windows binaries below match the study's R 4.5 package versions.
json_reader <- c(jsonlite = "1.9.1")

win45 <- function() {
  .Platform$OS.type == "windows" && R.version$arch == "x86_64" &&
    getRversion() >= "4.5.0" && getRversion() < "4.6.0"
}

study_library <- function(root) {
  lib <- file.path(root, "r-lib")
  if (win45()) file.path(lib, "win-4.5") else lib
}

study_versions <- function(lock) {
  packages <- jsonlite::fromJSON(lock, simplifyVector = FALSE)$Packages
  vapply(packages[setdiff(names(packages), "renv")], function(p) p$Version, character(1))
}

# Read installed versions from disk, including when an earlier setup was interrupted.
needed_versions <- function(versions, lib = NULL) {
  current <- vapply(names(versions), function(p) {
    if (!is.null(lib) && !file.exists(file.path(lib, p, "Meta", "package.rds"))) return(FALSE)
    tryCatch({
      utils::packageVersion(p, lib.loc = lib) == package_version(versions[[p]]) &&
        (is.null(lib) || isTRUE(tools::checkMD5sums(p, file.path(lib, p))))
    }, error = function(e) FALSE)
  }, logical(1))
  versions[!current]
}

# The dated repositories contain the exact Windows binaries for scripts/renv.lock.
# A current repository can otherwise fall back to compiling old packages from source.
win45_urls <- function(versions) {
  pkg <- names(versions)
  date <- rep("2025-04-11", length(pkg))
  date[pkg %in% c("ggplot2", "jsonlite", "pillar", "ragg", "stringi", "systemfonts")] <- "2025-03-07"
  date[pkg %in% c("ggridges", "pROC", "quanteda", "udpipe")] <- "2026-11-20"
  date[pkg == "textshaping"] <- "2024-04-01"
  paste0("https://packagemanager.posit.co/cran/", date, "/bin/windows/contrib/4.5/",
         pkg, "_", versions, ".zip")
}

install_win45 <- function(versions, lib) {
  needed <- needed_versions(versions, lib)
  if (!length(needed)) return(invisible(NULL))
  urls <- win45_urls(needed)
  dest <- tempfile("gls-packages-")
  if (!dir.create(dest)) stop("Could not create a temporary download directory.")
  on.exit(unlink(dest, recursive = TRUE), add = TRUE)
  files <- file.path(dest, basename(urls))
  message("Installing ", if (length(needed) == 1L) names(needed) else paste(length(needed), "packages"),
          " from precompiled Windows binaries.")
  # R 4.5 supports parallel downloads. Retry a failed file separately.
  fetch <- function(url, path) {
    tryCatch(suppressWarnings(utils::download.file(url, path, method = "libcurl",
                                                  mode = "wb", quiet = TRUE)),
             error = function(e) NULL)
  }
  valid <- function(path, pkg, version) {
    if (!file.exists(path)) return(FALSE)
    tryCatch({
      d <- read.dcf(unz(path, paste0(pkg, "/DESCRIPTION")), fields = c("Package", "Version", "Built"))
      isTRUE(nrow(d) == 1L && d[1, "Package"] == pkg && d[1, "Version"] == version &&
               grepl("^R 4[.]5[.][0-9]+; (x86_64-w64-mingw32)?; .*; windows$", d[1, "Built"]))
    }, warning = function(w) FALSE, error = function(e) FALSE)
  }
  fetch(urls, files)
  for (i in seq_along(files)) {
    pkg <- names(needed)[i]
    if (!valid(files[i], pkg, needed[[i]])) {
      fetch(urls[i], files[i])
      if (!valid(files[i], pkg, needed[[i]]))
        stop("Could not download or verify ", basename(files[i]), " from\n", urls[i],
             "\nCheck internet access and run main.R again. Completed packages will be reused.", call. = FALSE)
    }
    utils::install.packages(files[i], lib = lib, repos = NULL, type = "win.binary", quiet = TRUE)
    if (length(needed_versions(needed[i], lib)))
      stop("Could not verify the installation of ", pkg, ". Restart R and run main.R again.", call. = FALSE)
  }
}

# Check inputs before offering to download anything. Install only in the project.
prepare_resources <- function(root, glove, udp, packages) {
  lib <- study_library(root)
  lock <- file.path(root,"scripts","renv.lock")
  if (dir.exists(lib)) .libPaths(c(lib,.libPaths()))
  resources <- c(udp,glove)
  missing <- !file.exists(resources)
  if (any(missing & nzchar(Sys.getenv(c("GLS_UDPIPE","GLS_GLOVE")))))
    stop("Check the model path set in GLS_UDPIPE or GLS_GLOVE. Missing file(s)\n",
         paste(resources[missing],collapse="\n"),call.=FALSE)
  # On Windows, avoid loading a different jsonlite from the user's library before setup.
  local_lib <- if (win45()) lib else NULL
  restore <- (win45() && length(needed_versions(json_reader, lib)) > 0L) ||
    !requireNamespace("jsonlite", quietly = TRUE) ||
    length(needed_versions(study_versions(lock), local_lib)) > 0L
  if (restore || any(missing)) {
    tasks <- c(if (restore) if (win45()) "install precompiled R packages in r-lib/win-4.5/" else
                 "restore the study's R packages in r-lib/",
               if (missing[1]) "download English UDPipe (16 MB)",
               if (missing[2]) "download GloVe (862 MB)")
    question <- paste0("Setup will ",paste(tasks,collapse=", then "),".")
    consent <- "--setup" %in% commandArgs(trailingOnly=TRUE)
    if (!consent && interactive()) consent <- isTRUE(utils::askYesNo(paste(question,"Continue?")))
    if (!consent) stop(question,"\nClick Source and approve setup, or run Rscript --vanilla main.R --setup.",call.=FALSE)
    message(question)
    install_resources(root,restore,missing)
    if (dir.exists(lib)) .libPaths(c(lib,.libPaths()))
  }
  if (win45() && restore) {
    remaining <- needed_versions(study_versions(lock), lib)
    if (length(remaining)) stop("Check these packages in r-lib/win-4.5/ and run main.R again: ",
                                paste(names(remaining), collapse = ", "), call. = FALSE)
  }
  needs <- packages[!vapply(packages,requireNamespace,logical(1),quietly=TRUE)]
  if (length(needs)) stop("R could not load ",paste(needs,collapse=", "),
                          ". Restart R and check the installation messages.",call.=FALSE)
}

install_resources <- function(root,restore,missing) {
  original <- options(timeout=max(1800,getOption("timeout")),repos=c(CRAN="https://cloud.r-project.org"))
  on.exit(options(original),add=TRUE)
  bundle <- Sys.getenv("SSL_CERT_FILE")
  if (nzchar(bundle) && file.exists(bundle) && !nzchar(Sys.getenv("CURL_CA_BUNDLE")) &&
      !nzchar(Sys.getenv("R_LIBCURL_CAINFO"))) {
    Sys.setenv(CURL_CA_BUNDLE=bundle,R_LIBCURL_CAINFO=bundle)
  }
  if (restore) {
    # Restore in a fresh process so already-loaded packages cannot block an update.
    runner <- file.path(R.home("bin"),"Rscript")
    code <- system2(runner,c("--vanilla",shQuote(file.path(root,"scripts","setup.R")),
                             "--install-packages",shQuote(root)))
    if (code!=0L) stop("Package installation failed. See the messages above.",call.=FALSE)
  }
  udp <- "english-ewt-ud-2.5-191206.udpipe"
  target <- file.path(root,"scripts",udp)
  glove <- "glove.6B.300d.txt"
  dest <- file.path(root,"models",glove)
  install_checked <- function(path,target,md5) {
    if (!identical(unname(tools::md5sum(path)),md5)) stop("Unexpected model digest for ",target)
    if (!file.exists(target) && !file.copy(path,target,overwrite=FALSE)) stop("Could not create ",target)
    if (!identical(unname(tools::md5sum(target)),md5)) stop("Inspect existing model at ",target)
  }
  if (missing[1]) {
    temp <- tempfile(fileext=".udpipe")
    download.file(paste0("https://raw.githubusercontent.com/jwijffels/udpipe.models.ud.2.5/master/inst/udpipe-ud-2.5-191206/",udp),
                  temp,mode="wb")
    install_checked(temp,target,"4284eb5c16348e716d739b8ecec7de6d")
  }
  if (missing[2]) {
    dir.create(dirname(dest),showWarnings=FALSE,recursive=TRUE)
    z <- tempfile(fileext=".zip")
    download.file("https://huggingface.co/stanfordnlp/glove/resolve/main/glove.6B.zip",z,mode="wb")
    con <- unz(z,glove,open="rb")
    lines <- tryCatch(readLines(con,n=100000L,encoding="UTF-8"),finally=close(con))
    if (length(lines)!=100000L) stop("Incomplete GloVe vocabulary.")
    temp <- tempfile(fileext=".txt")
    con <- file(temp,"wb")
    tryCatch(writeLines(lines,con,useBytes=TRUE),finally=close(con))
    install_checked(temp,dest,"a8d5aa9a88d447d90b53f355be1d2a3c")
  }
}

run_study <- function(root, stages, target_corpora, min_words, pseudo_dyads, bootstrap_draws, seed) {
  here <- function(...) file.path(root,...)
  message("GLS study | ",root)
  min_turn_length <- as.integer(min_words)
  TARGET_PSEUDO_N <- as.integer(Sys.getenv("GLS_PSEUDO_N",as.character(pseudo_dyads)))
  N_ITER <- as.integer(Sys.getenv("GLS_BOOT_N",as.character(bootstrap_draws)))
  SEED_VAL <- as.integer(seed)
  if (anyNA(c(min_turn_length,SEED_VAL)) || min_turn_length<1L) stop("Check the word cutoff and seed.")
  workers <- as.integer(Sys.getenv("GLS_WORKERS","1"))
  if (is.na(workers) || workers<1L) stop("GLS_WORKERS must be a positive integer.")
  if (.Platform$OS.type=="windows" || interactive()) workers <- 1L
  vocab_limit <- 100000L
  use_tfidf <- FALSE
  MAX_ITERATIONS <- 50L                         # maximum attempts per requested pair
  CALC_SLOPE <- FALSE
  # The primary replication keeps the published baseline conventions.
  # "matched" uses both endpoints for pseudo C2C and orders asymmetric roles as specified in the text.
  pseudo_mode <- match.arg(Sys.getenv("GLS_PSEUDO_MODE","legacy"), c("matched","legacy"))
  glove_embedding_path <- Sys.getenv("GLS_GLOVE", here("models", "glove.6B.300d.txt"))
  udpipe_path <- Sys.getenv("GLS_UDPIPE", here("scripts", "english-ewt-ud-2.5-191206.udpipe"))
  prediction_figure_config <- list(project_root = root, include_switchboard = "Switchboard" %in% target_corpora)
  if (anyNA(c(TARGET_PSEUDO_N,N_ITER)) || TARGET_PSEUDO_N < 1L || N_ITER < 2L)
    stop("Set GLS_PSEUDO_N >= 1 and GLS_BOOT_N >= 2.")
  if (!length(target_corpora) || anyDuplicated(target_corpora)) stop("Invalid corpus selection.")
  if (getRversion() < "4.2.0") stop("Use R 4.2 or newer. See scripts/renv.lock for tested versions.")
  dir.create(here("data"),showWarnings=FALSE,recursive=TRUE)
  status <- here("data","run_status.txt")
  writeLines("INCOMPLETE - preflight", status)
  scripts <- here("scripts",c("setup.R","common.R",stages))
  missing <- scripts[!file.exists(scripts)]
  if (length(missing)) stop("Missing scripts: ", paste(missing,collapse=", "))
  for (path in scripts) invisible(parse(path, encoding = "UTF-8"))
  source(here("scripts","common.R"),local=TRUE,encoding="UTF-8")
  processed <- setNames(lapply(target_corpora, input_files),target_corpora)
  prediction_figure_config$processed_files <- processed
  empty <- names(processed)[lengths(processed) == 0L]
  if (length(empty)) {
    filenames <- c(Artwalk="artwalk_clean.rds",CANDOR="candor_clean.rds",
                   Switchboard="switchboard_clean.rds",LF_Podcast="LF_Podcast_clean.rds")
    stop("Place these processed files in ",here("input")," and run main.R again.\n",
         paste(filenames[empty],collapse="\n"),call.=FALSE)
  }
  packages <- c("data.table","stringr","dplyr","tidyr","Matrix","quanteda","udpipe","ggplot2",
                "scales","patchwork","MASS","ggridges","pROC")
  prepare_resources(root,glove_embedding_path,udpipe_path,packages)
  if (!capabilities("cairo")) stop("The PDF and EPS exports need a Cairo-enabled R installation.")
  suppressPackageStartupMessages({
    library(data.table)
    library(dplyr)
    library(tidyr)
    library(ggplot2)
  })
  RNGkind("Mersenne-Twister", "Inversion", "Rejection")
  set.seed(SEED_VAL)
  paths <- c(here("main.R"),here("scripts","renv.lock"),scripts,unlist(processed,use.names=FALSE),glove_embedding_path,udpipe_path)
  manifest <- data.frame(path=substring_if_local(paths),bytes=file.info(paths)$size,
                         md5=unname(tools::md5sum(paths)))
  if (anyNA(manifest)) stop("Failed to fingerprint an input.")
  write.csv(manifest, here("data","run_inputs.csv"),row.names=FALSE)
  dput(list(corpora=target_corpora, min_words=min_turn_length, vocab_limit=vocab_limit,
            tfidf=use_tfidf, workers=workers, ratings="pre-merge rows", n_pseudo=TARGET_PSEUDO_N, max_attempts=MAX_ITERATIONS,
            n_boot=N_ITER, seed=SEED_VAL, slopes=CALC_SLOPE, pseudo_mode=pseudo_mode,
            rng=RNGkind()),file=here("data","run_config.R"))
  for (stage in stages) {
    if (stage=="08_eval_prediction.R" && !all(c("CANDOR","Artwalk") %in% target_corpora)) {
      message("Combined prediction figure requires both CANDOR and Artwalk. Skipping that figure.")
      next
    }
    writeLines(paste("INCOMPLETE -",stage), status)
    message("\n[",match(stage,stages),"/",length(stages),"] ",stage)
    stage_env <- new.env(parent=environment())
    source(here("scripts",stage),local=stage_env, encoding="UTF-8")
    if (stage=="08_eval_prediction.R") {
      predictions <- stage_env$prediction_figure_results
      if (any(predictions$correlations$Status!="ok") || any(predictions$odds_ratios$Status!="ok"))
        stop("Nonestimable prediction result. Inspect data/prediction_results before continuing.")
      rm(predictions)
    }
    rm(stage_env)
    invisible(gc())
  }
  expected <- c(Artwalk=48L,CANDOR=240L,Switchboard=170L,LF_Podcast=75L)
  totals <- do.call(rbind,lapply(target_corpora,function(name) {
    scores <- auc_inputs(name)
    data.frame(Corpus=name,Observed=nrow(scores$real),Study_N=unname(expected[name]),
               Matched_N=nrow(scores$real)==unname(expected[name]),Pseudo=nrow(scores$pseudo),Bootstrap=N_ITER)
  }))
  write.csv(totals,here("data","sample_counts.csv"),row.names=FALSE)
  if (!all(totals$Matched_N) || length(target_corpora)!=4L || TARGET_PSEUDO_N!=1000L || N_ITER!=1000L)
    message("Run sizes differ from the four-corpus study. See sample_counts.csv.")
  writeLines(capture.output(sessionInfo()),here("data","sessionInfo.txt"))
  writeLines("COMPLETE - all selected stages finished. Check sample counts, model diagnostics and reference results.",status)
  message("\nFinished. ",sum(totals$Observed)," dyads across ",nrow(totals)," corpora.",
          "\nAUC table and bootstrap figure in data/",
          "\nCorrelations and odds ratios in data/prediction_results/",
          "\nInteraction-quality and condition figures in figures/")
  invisible(totals)
}

# Internal command called only after setup is requested in main.R.
if (sys.nframe()==0L && identical(commandArgs(TRUE)[1L],"--install-packages")) {
  root <- normalizePath(commandArgs(TRUE)[2L],winslash="/",mustWork=TRUE)
  lib <- study_library(root)
  lock <- file.path(root,"scripts","renv.lock")
  dir.create(lib,recursive=TRUE,showWarnings=FALSE)
  if (!dir.exists(lib) || file.access(lib, 2L) != 0L) stop("Cannot write to ",lib,call.=FALSE)
  .libPaths(c(lib,.libPaths()))
  options(repos=c(CRAN="https://cloud.r-project.org"),timeout=max(1800,getOption("timeout")))
  if (win45()) {
    # Bootstrap the JSON reader before reading the rest of the lockfile.
    install_win45(json_reader, lib)
    install_win45(study_versions(lock), lib)
  } else {
    if (!requireNamespace("renv",quietly=TRUE)) install.packages("renv",lib=lib)
    if (!requireNamespace("renv",quietly=TRUE))
      stop("Could not install renv. Check internet access and write permissions in r-lib/.",call.=FALSE)
    renv::restore(project=root,library=lib,lockfile=lock,exclude="renv",prompt=FALSE)
  }
}
