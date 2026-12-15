# Adjacent turns of different speakers in the same dyad. Transform before averaging.
slope <- function(y,x) {
  keep <- is.finite(y) & is.finite(x)
  if (sum(keep)<3L) return(NA_real_)
  unname(coef(lm(y[keep] ~ x[keep]))[2L])
}
for (name in target_corpora) {
  d <- as.data.table(readRDS(here("data",name,"annotated.rds")))
  f <- read_features(name,d)
  j <- which(d$turn_id_dyad>1L)
  i <- j-1L
  if (!length(j) || any(i<1L) || any(d$dyad_id[i]!=d$dyad_id[j]) ||
      any(d$turn_id_dyad[i]+1L!=d$turn_id_dyad[j]) || any(d$speaker_id[i]==d$speaker_id[j]))
    stop(name,": invalid turn adjacency.")
  for (m in suffixes) {
    val <- rep(NA_real_,nrow(d))
    val[j] <- row_cos(f[[m]],i,j)
    set(d,j=paste0("cosine_",m),value=val)
    set(d,j=paste0("z_cosine_",m),value=fisher_z(val))
  }
  metrics <- c(paste0("cosine_",suffixes),paste0("z_cosine_",suffixes))
  surveys <- grep("^survey_",names(d),value=TRUE)
  surveys <- surveys[vapply(d[,..surveys],is.numeric,logical(1))]
  # The five CANDOR outcome items use the pre-merge means saved by stage 01.
  out <- d[,c(list(condition=condition[1L]),lapply(.SD,function(x) {
    if (all(is.na(x))) NA_real_ else mean(x,na.rm=TRUE)
  })),by=.(corpus,dyad_id),.SDcols=c(metrics,surveys)]
  setnames(out,metrics,paste0(metrics,"_avg"))
  if (length(surveys)) setnames(out,surveys,paste0("avg_",surveys))
  if (name=="CANDOR") {
    ratings <- as.data.frame(readRDS(here("data",name,"survey_before_merge.rds")))
    if (anyDuplicated(ratings$dyad_id) || !setequal(out$dyad_id,ratings$dyad_id))
      stop("CANDOR survey keys do not match dyad scores.")
    order_by_id <- match(out$dyad_id,ratings$dyad_id)
    for (item in setdiff(names(ratings),"dyad_id")) set(out,j=item,value=ratings[[item]][order_by_id])
  }
  if (CALC_SLOPE) {
    slopes <- d[,lapply(.SD,slope,x=turn_id_dyad),by=dyad_id,.SDcols=paste0("z_cosine_",suffixes)]
    out[, (paste0("slope_z_",suffixes)) := slopes[,-1L]]
  }
  save_rds(out,here("data",name,"t2t_scores.rds"))
  rm(d,f,out)
}
