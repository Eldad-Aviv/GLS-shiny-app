# Sample with replacement across pseudo pairs, never within a pair of source dyads.
# A matched row means the two selected turns have the same original turn_id_dyad.
# T2T compares one matched row with the next. Only matched mode uses all rows for C2C.
make_pairs <- function(d,name) {
  dyads <- unique(d$dyad_id)
  n <- length(dyads)
  if (n < 2L) stop(name,": two or more source dyads are required.")
  roles <- unique(d$role)
  by_role <- name %in% c("Artwalk","LF_Podcast")
  if (pseudo_mode=="legacy")
    by_role <- name=="Artwalk" || (length(roles)>1L && !any(grepl("Speaker",roles,fixed=TRUE)))
  if (by_role && length(roles)!=2L) stop(name,": expected two complementary roles.")
  if (by_role && pseudo_mode!="legacy") {
    leading <- which(tolower(roles) %in% c("director","dir","d","host","lex","lex fridman"))
    if (identical(leading,2L)) roles <- rev(roles)
  }
  rows <- split(seq_len(nrow(d)),factor(match(d$dyad_id,dyads),levels=seq_len(n)))
  speakers <- lapply(rows,function(k) {
    group <- if (by_role) match(d$role[k],roles) else match(d$speaker_id[k],unique(d$speaker_id[k]))
    if (!setequal(group,1:2)) stop(name,": invalid dyadic speaker or role assignment.")
    list(k[group==1L], k[group==2L])
  })
  # Sampling integer positions avoids sample(single_numeric_ID, 1) drawing from 1:ID.
  set.seed(SEED_VAL)
  out <- vector("list",TARGET_PSEUDO_N)
  count <- 0L
  for (attempt in seq_len(TARGET_PSEUDO_N*MAX_ITERATIONS)) {
    one <- sample.int(n,1L)
    two <- sample.int(n-1L,1L)
    if (two>=one) two <- two+1L
    a <- speakers[[one]][[if (by_role) 1L else sample.int(2L,1L)]]
    b <- speakers[[two]][[if (by_role) 2L else sample.int(2L,1L)]]
    pos <- match(d$turn_id_dyad[a],d$turn_id_dyad[b])
    keep <- !is.na(pos)
    if (sum(keep)<3L) next
    count <- count+1L
    out[[count]] <- list(a=a[keep],b=b[pos[keep]])
    if (count==TARGET_PSEUDO_N) break
  }
  if (count!=TARGET_PSEUDO_N) stop(name,": generated ",count," of ",TARGET_PSEUDO_N,
    " pseudo pairs. Check role labels and overlap of original turn positions. At least 3 matched rows are required.")
  message(name,": ",count," pseudo pairs in ",attempt," draws, ",if(by_role) "cross-role" else "symmetric",
          ", C2C mode ",pseudo_mode,".")
  out
}
for (name in target_corpora) {
  d <- as.data.table(readRDS(here("data",name,"annotated.rds")))
  f <- read_features(name,d)
  pairs <- make_pairs(d,name)
  # Compute repeated draws once, keeping their multiplicity in the exported sample.
  first_a <- vapply(pairs,function(p) p$a[1L],integer(1))
  first_b <- vapply(pairs,function(p) p$b[1L],integer(1))
  count <- vapply(pairs,function(p) length(p$a),integer(1))
  keys <- paste(first_a,first_b,count,sep="/")
  ref <- match(keys,unique(keys))
  unique_pairs <- pairs[!duplicated(keys)]
  out <- data.table(pseudo_dyad=paste0("S_",seq_along(pairs)),corpus=name,condition="Pseudo",
                    source_dyad_a=d$dyad_id[first_a],source_dyad_b=d$dyad_id[first_b],
                    first_row_a=first_a,first_row_b=first_b,matched_rows=count,
                    role_a=d$role[first_a],role_b=d$role[first_b])
  if (any(out$source_dyad_a==out$source_dyad_b)) stop("Pseudo pair came from one source dyad.")
  left <- lapply(unique_pairs,function(p) p$a[-length(p$a)])
  right <- lapply(unique_pairs,function(p) p$b[-1L])
  prev <- unlist(left,use.names=FALSE)
  curr <- unlist(right,use.names=FALSE)
  group <- rep(seq_along(left),lengths(left))
  for (m in suffixes) {
    local_scores <- row_cos(f[[m]],prev,curr)
    means <- as.numeric(rowsum(local_scores,group,reorder=FALSE))/lengths(left)
    global <- if (pseudo_mode=="legacy") speaker_many(f[[m]],left,right) else
      speaker_many(f[[m]],lapply(unique_pairs,`[[`,"a"),lapply(unique_pairs,`[[`,"b"))
    set(out,j=paste0("cosine_",m,"_avg"),value=means[ref])
    set(out,j=paste0("c2c_",m),value=global[ref])
  }
  setorder(out,pseudo_dyad)
  save_rds(out,here("data",name,"pseudo_scores.rds"))
  rm(d,f,out,pairs,unique_pairs,left,right,prev,curr,group)
}
