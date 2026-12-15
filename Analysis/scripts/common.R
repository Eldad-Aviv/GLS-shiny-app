# Shared validation and numerical routines. Sourced by main.R.
input_files <- function(name) {
  folder <- here("corpora",name,"processed")
  files <- sort(list.files(folder,pattern="_clean\\.rds$",full.names=TRUE,ignore.case=TRUE),method="radix")
  flat <- list.files(here("input"),pattern="_clean\\.rds$",full.names=TRUE,ignore.case=TRUE)
  flat <- flat[tolower(basename(flat))==paste0(tolower(name),"_clean.rds")]
  if (length(flat)>1L || (length(files) && length(flat))) stop(name,": ambiguous processed files.")
  if (length(flat)) files <- flat
  files
}
substring_if_local <- function(paths) {
  paths <- normalizePath(paths, winslash="/",mustWork=TRUE)
  ifelse(startsWith(paths,paste0(root,"/")),substring(paths,nchar(root)+2L),paths)
}
require_columns <- function(x, keys, label) {
  if (!is.data.frame(x) || !nrow(x) || anyDuplicated(names(x))) stop(label,": empty or malformed data frame")
  absent <- setdiff(keys,names(x))
  if (length(absent)) stop(label,": missing columns ",paste(absent,collapse=", "))
  invisible(TRUE)
}
save_rds <- function(x,path) {
  tmp <- tempfile(tmpdir=dirname(path))
  on.exit(unlink(tmp),add=TRUE)
  saveRDS(x,tmp)
  if (!file.rename(tmp,path)) stop("Cannot replace ",path)
}
fisher_z <- function(r) atanh(pmin(pmax(r,-1+1e-7),1-1e-7))
suffixes <- c("token","lemma","pos","glove")
raw_metrics <- c(paste0("cosine_",suffixes,"_avg"),paste0("c2c_",suffixes))
read_features <- function(name, turns) {
  x <- readRDS(here("data",name,"features.rds"))
  if (!identical(turns$turn_id,x$turn_ids)) stop(name,": feature IDs do not match annotation order.")
  for (m in suffixes) {
    if (nrow(x[[m]])!=nrow(turns) || !identical(rownames(x[[m]]),as.character(turns$turn_id)))
      stop(name,": feature row mismatch for ",m)
  }
  x
}
# Work in blocks to bound dense GloVe allocations on long conversations.
row_cos <- function(mat,i,j) {
  stopifnot(length(i)==length(j),length(i)>0L)
  out <- numeric(length(i))
  for (start in seq.int(1L,length(i),by=8192L)) {
    k <- start:min(start+8191L,length(i))
    out[k] <- Matrix::rowSums(mat[i[k],,drop=FALSE]*mat[j[k],,drop=FALSE])
  }
  if (any(!is.finite(out)) || any(abs(out)>1+1e-8)) stop("Invalid turn cosine.")
  pmax(-1,pmin(1,out))
}
# Identical speaker aggregation for real and matched pseudo pairs.
speaker_cos <- function(mat,i,j) {
  if (!length(i) || !length(j)) stop("Missing speaker in pair.")
  aggregate <- if (inherits(mat,"sparseMatrix")) Matrix::colSums else base::colMeans
  a <- aggregate(mat[i,,drop=FALSE])
  b <- aggregate(mat[j,,drop=FALSE])
  den <- sqrt(sum(a*a))*sqrt(sum(b*b))
  if (den==0) return(0)
  value <- sum(a*b)/den
  if (!is.finite(value) || abs(value)>1+1e-8) stop("Invalid speaker cosine.")
  max(-1,min(1,value))
}
read_score_pair <- function(name) {
  a <- as.data.frame(readRDS(here("data",name,"t2t_scores.rds")))
  b <- as.data.frame(readRDS(here("data",name,"c2c_scores.rds")))
  keys <- c("dyad_id","corpus","condition")
  require_columns(a,c(keys,raw_metrics[1:4]),name)
  require_columns(b,c(keys,raw_metrics[5:8]),name)
  if (anyNA(a$dyad_id) || anyNA(b$dyad_id) || anyDuplicated(a$dyad_id) ||
      anyDuplicated(b$dyad_id) || !setequal(a$dyad_id,b$dyad_id)) stop(name,": real dyad key mismatch.")
  b <- b[match(a$dyad_id,b$dyad_id),,drop=FALSE]
  if (!identical(a$condition,b$condition) || !all(a$corpus==name) || !all(b$corpus==name))
    stop(name,": inconsistent corpus or condition.")
  cbind(a,b[setdiff(names(b),keys)])
}
auc_inputs <- function(name) {
  real <- read_score_pair(name)
  pseudo <- as.data.frame(readRDS(here("data",name,"pseudo_scores.rds")))
  require_columns(pseudo,c("pseudo_dyad","corpus",raw_metrics),name)
  if (nrow(pseudo)!=TARGET_PSEUDO_N || anyDuplicated(pseudo$pseudo_dyad) ||
      anyNA(pseudo$pseudo_dyad) || !all(pseudo$corpus==name)) stop(name,": invalid pseudo sample.")
  for (z in list(real,pseudo)) {
    for (m in raw_metrics) if (!is.numeric(z[[m]]) || any(!is.finite(z[[m]])) || any(abs(z[[m]])>1+1e-8))
      stop(name,": invalid input for AUC in ",m,". No unmatched or silently dropped rows allowed.")
  }
  list(real=real, pseudo=pseudo)
}
# Sum many speakers at once. A sparse incidence matrix avoids scanning a complete
# corpus vocabulary separately for each draw. Keep dense embeddings in small blocks.
speaker_many <- function(mat,left,right) {
  if (!inherits(mat,"sparseMatrix"))
    return(vapply(seq_along(left),function(k) speaker_cos(mat,left[[k]],right[[k]]),numeric(1)))
  add <- function(rows) {
    s <- Matrix::sparseMatrix(i=rep(seq_along(rows),lengths(rows)),j=unlist(rows,use.names=FALSE),
                             x=1,dims=c(length(rows),nrow(mat)))
    s %*% mat
  }
  a <- add(left)
  b <- add(right)
  den <- sqrt(Matrix::rowSums(a*a))*sqrt(Matrix::rowSums(b*b))
  out <- Matrix::rowSums(a*b)/ifelse(den==0,1,den)
  out[den==0] <- 0
  if (any(!is.finite(out)) || any(abs(out)>1+1e-8)) stop("Invalid aggregate cosine.")
  pmax(-1,pmin(1,out))
}
