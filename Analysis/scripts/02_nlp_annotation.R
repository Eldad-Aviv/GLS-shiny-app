# Resolve the exact NLP inputs before processing. Avoid implicit model upgrades.
load_embeddings <- function(path,n) {
  x <- fread(path,header=FALSE,sep=" ",quote="",na.strings=NULL,encoding="UTF-8",
             nrows=n,showProgress=FALSE)
  if (nrow(x)!=n || ncol(x)!=301L || anyNA(x[[1]]) || anyDuplicated(x[[1]]))
    stop("Expected ",n," unique words and 300 coefficients per word in ",path)
  words <- x[[1L]]
  x[[1L]] <- NULL
  m <- as.matrix(x)
  if (!is.numeric(m) || any(!is.finite(m))) stop("Invalid GloVe coefficients.")
  rownames(m) <- words
  m
}
emb <- load_embeddings(glove_embedding_path,vocab_limit)
model <- udpipe::udpipe_load_model(udpipe_path)
annotate_block <- function(d) {
  a <- udpipe::udpipe_annotate(model,x=d$text,doc_id=as.character(d$turn_id),parser="none")
  if (length(a$error) && any(nzchar(a$error,keepNA=FALSE))) stop("UDPipe error: ",paste(unique(a$error),collapse=" "))
  tokens <- as.data.table(as.data.frame(a))
  require_columns(tokens,c("doc_id","lemma","upos"),"UDPipe output")
  tokens <- tokens[!is.na(lemma) & !is.na(upos) & !upos %in% c("PUNCT","SYM")]
  if (!nrow(tokens)) stop("No valid tokens in an annotation block.")
  # One lookup per token. Repeated lemmas keep their occurrence weights.
  tokens[,word_index:=match(lemma,rownames(emb))]
  tokens[,turn_id:=as.integer(as.character(doc_id))]
  if (anyNA(tokens$turn_id) || !all(tokens$turn_id %in% d$turn_id)) stop("Unknown UDPipe turn ID.")
  tokens[, {
    k <- word_index[!is.na(word_index)]
    v <- if (length(k)) colMeans(emb[k,,drop=FALSE]) else numeric(ncol(emb))
    list(lemmas_str=paste(lemma,collapse=" "),pos_str=paste(upos,collapse=" "),
         turn_vector=list(unname(v)),n_in_vocab=length(k))
  },by=turn_id]
}
for (name in target_corpora) {
  d <- as.data.table(readRDS(here("data",name,"cleaned.rds")))
  if (anyDuplicated(d$turn_id) || anyNA(d$turn_id)) stop(name,": invalid turn IDs.")
  # Dependency arcs are unused. Tokenization, lemmatization and POS tagging stay enabled.
  blocks <- split(seq_len(nrow(d)),ceiling(seq_len(nrow(d))/400L))
  annotate <- function(k) annotate_block(d[k])
  message(name,": ",length(blocks)," annotation blocks, ",workers," worker(s).")
  chunks <- if (workers==1L) lapply(blocks,annotate) else {
    parallel::mclapply(blocks,annotate,mc.cores=workers,mc.set.seed=FALSE)
  }
  if (any(!vapply(chunks,is.data.frame,logical(1)))) stop(name,": UDPipe worker failed.")
  ann <- rbindlist(chunks)
  rm(chunks)
  if (anyDuplicated(ann$turn_id)) stop(name,": duplicate annotation ID.")
  out <- ann[d,on="turn_id"]
  if (!identical(out$turn_id,d$turn_id)) stop(name,": annotation order mismatch.")
  if (anyNA(out$n_in_vocab)) {
    warning(name,": ",sum(is.na(out$n_in_vocab))," empty token sets. Preserving their zero vectors.")
    out[is.na(n_in_vocab), `:=`(lemmas_str="",pos_str="",turn_vector=rep(list(numeric(ncol(emb))),.N),n_in_vocab=0L)]
  }
  if (all(out$n_in_vocab==0L)) stop(name,": no words matched GloVe.")
  message(name,": ",nrow(out)," annotated turns, ",sum(out$n_in_vocab==0L)," without an embedding.")
  save_rds(out,here("data",name,"annotated.rds"))
  rm(out,d,ann)
}
