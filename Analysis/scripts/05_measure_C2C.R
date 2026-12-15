# Collapse each speaker's normalized turn rows within the original dyad.
for (name in target_corpora) {
  d <- as.data.table(readRDS(here("data",name,"annotated.rds")))
  f <- read_features(name,d)
  by_speaker <- d[,.(rows=list(.I)),by=.(dyad_id,speaker_id)]
  pairs <- by_speaker[,{
    if (.N!=2L) stop("Expected exactly two speakers.")
    list(left=list(rows[[1L]]),right=list(rows[[2L]]))
  },by=dyad_id]
  # Keep original keys. Numeric conversion loses e.g. '001' and alphanumeric IDs.
  out <- d[,.(corpus=corpus[1L],condition=condition[1L]),by=dyad_id]
  stopifnot(identical(out$dyad_id,pairs$dyad_id))
  for (m in suffixes) {
    val <- vapply(seq_len(nrow(pairs)),function(k)
      speaker_cos(f[[m]],pairs$left[[k]],pairs$right[[k]]),numeric(1))
    set(out,j=paste0("c2c_",m),value=val)
    set(out,j=paste0("z_c2c_",m),value=fisher_z(val))
  }
  save_rds(out,here("data",name,"c2c_scores.rds"))
  rm(d,f,out,pairs,by_speaker)
}
