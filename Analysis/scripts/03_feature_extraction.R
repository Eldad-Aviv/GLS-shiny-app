# Preserve the comparison pipeline's unit-length turn vectors before both aggregations.
normalized_dfm <- function(text,ids) {
  text[is.na(text)] <- ""
  corp <- quanteda::corpus(text,docnames=as.character(ids))
  toks <- quanteda::tokens(corp,remove_punct=TRUE,remove_symbols=TRUE)
  x <- quanteda::dfm(toks)
  if (use_tfidf) x <- quanteda::dfm_tfidf(x)
  x <- methods::as(x,"dgCMatrix")
  if (ncol(x)==0L || !identical(rownames(x),as.character(ids))) stop("Invalid document-feature matrix.")
  norms <- sqrt(Matrix::rowSums(x^2))
  norms[norms==0] <- 1
  # Scale only nonzero entries. Dividing an empty sparse row by zero can densify the matrix.
  x@x <- x@x/norms[x@i+1L]
  if (any(!is.finite(x@x))) stop("Nonfinite feature values.")
  x
}
for (name in target_corpora) {
  d <- readRDS(here("data",name,"annotated.rds"))
  if (any(lengths(d$turn_vector)!=300L)) stop(name,": invalid embedding dimensions.")
  g <- do.call(rbind,d$turn_vector)
  if (!is.numeric(g) || any(!is.finite(g))) stop(name,": nonfinite embeddings.")
  norms <- sqrt(rowSums(g^2))
  norms[norms==0] <- 1
  g <- g/norms
  rownames(g) <- as.character(d$turn_id)
  out <- list(token=normalized_dfm(d$text,d$turn_id),lemma=normalized_dfm(d$lemmas_str,d$turn_id),
              pos=normalized_dfm(d$pos_str,d$turn_id),glove=g,turn_ids=d$turn_id)
  save_rds(out,here("data",name,"features.rds"))
  rm(out,g,d)
}
