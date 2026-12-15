# Keep transcript order within dyads. Never infer friendship from a missing value.
first_known <- function(x) x[which(!is.na(x))[1L]]
condition_value <- function(x) {
  v <- unique(x[!is.na(x) & nzchar(x)])
  if (length(v)>1L) stop("Conflicting conditions in one dyad.")
  v[1L]
}
for (name in target_corpora) {
  files <- processed[[name]]
  parts <- lapply(files,function(f) {
    x <- as.data.table(readRDS(f))
    require_columns(x,c("corpus","dyad_id","speaker_id","role","raw_text"),f)
    if (any(tolower(trimws(as.character(x$corpus)))!=tolower(name)) || anyNA(x$corpus))
      stop("Unexpected corpus label in ",f)
    for (id in c("dyad_id","speaker_id","role")) {
      if (anyNA(x[[id]]) || any(!nzchar(trimws(as.character(x[[id]]))))) stop("Missing ",id," in ",f)
      if (is.factor(x[[id]]) || is.character(x[[id]])) set(x,j=id,value=trimws(as.character(x[[id]])))
    }
    x
  })
  if (anyDuplicated(unlist(lapply(parts,function(x) unique(as.character(x$dyad_id))),use.names=FALSE)))
    stop(name,": a dyad occurs in multiple processed files. Resolve duplicate or split transcripts first.")
  dt <- rbindlist(parts,use.names=TRUE,fill=TRUE)
  rm(parts)
  set(dt,j="corpus",value=name)
  if (!"condition" %in% names(dt)) dt[, condition := NA_character_]
  dt[, condition := trimws(as.character(condition))]
  if (name=="Artwalk") {
    label <- tolower(dt$condition)
    if (any(!is.na(label) & nzchar(label) & !label %in% c("friend","friends","stranger","strangers")))
      stop("Unknown Artwalk condition. Expected Friends or Strangers.")
    dt[,condition:=ifelse(label %in% c("friend","friends"),"Friends",
                         ifelse(label %in% c("stranger","strangers"),"Strangers",NA_character_))]
  }
  dt[,condition := condition_value(condition),by=dyad_id]
  if (name=="Artwalk" && anyNA(dt$condition)) stop("Artwalk dyad missing relationship status.")
  if (all(c("text","grp","turn_id_dyad","turn_id","doc_id") %in% names(dt)))
    stop(name,": supply the processed *_clean.rds input before turn filtering and merging.")
  # Preserve the original within-dyad exposure of questionnaire items. Filtering and
  # merging speech first would inadvertently change the relative weights of the two speakers.
  if (name=="CANDOR") {
    required <- paste0("survey_",c("how_enjoyable","in_common","conversationalist","i_like_you","you_like_me"))
    require_columns(dt,required,name)
    if (!all(vapply(dt[,..required],is.numeric,logical(1)))) stop("CANDOR survey items must be numeric.")
    ratings <- dt[,lapply(.SD,function(v) {
      if (any(is.infinite(v))) stop("Nonfinite CANDOR rating.")
      if (all(is.na(v))) NA_real_ else mean(v,na.rm=TRUE)
    }),by=dyad_id,.SDcols=required]
    setnames(ratings,required,paste0("avg_",required))
    dir.create(here("data",name),recursive=TRUE,showWarnings=FALSE)
    save_rds(ratings,here("data",name,"survey_before_merge.rds"))
  }
  # Preserve the order in which dyads appear. Only explicit within-dyad sequence numbers override row order.
  ids <- unique(dt$dyad_id)
  dt[,dyad_order:=match(dyad_id,ids)]
  if ("turn_id_dyad" %in% names(dt)) {
    idx <- suppressWarnings(as.numeric(as.character(dt$turn_id_dyad)))
    if (any(!is.finite(idx)) || anyDuplicated(data.frame(dyad=dt$dyad_id,idx=idx)))
      stop(name,": turn_id_dyad must be finite and unique per dyad.")
    dt[,source_order:=idx]
    setorder(dt,dyad_order,source_order)
  } else setorder(dt,dyad_order)
  dt[,raw_text:=as.character(raw_text)]
  dt[,text:=stringr::str_to_lower(raw_text,locale="en")]
  dt[,text:=stringr::str_remove_all(text,"[[:punct:]]")]
  # Retain the original four passes and word filter for the comparison study.
  filler <- "(?!mom|am|ham)[u*|h*|m*|o*|a*]+[m*|h*|u*|a*]+"
  for (pat in c(paste0("^",filler,"\\s"),paste0("\\s",filler,"\\s"),
                paste0("\\s",filler,"$"),paste0("^",filler,"$")))
    dt[,text:=stringr::str_replace_all(text,pat," ")]
  dt[,text:=stringr::str_squish(text)]
  before <- nrow(dt)
  dt <- dt[!is.na(text) & nzchar(text) & lengths(strsplit(text," ",fixed=TRUE))>=min_turn_length]
  if (!nrow(dt) || !setequal(ids,dt$dyad_id)) stop(name,": at least one dyad lost all turns.")
  validate <- dt[,.(speakers=uniqueN(speaker_id)),by=dyad_id]
  if (any(validate$speakers!=2L)) stop(name,": each retained dyad needs two distinct speakers. Check ",
                                       paste(head(validate[speakers!=2L,dyad_id]),collapse=", "))
  if (any(dt[,uniqueN(role),by=.(dyad_id,speaker_id)]$V1 != 1L))
    stop(name,": a speaker has conflicting within-dyad roles.")
  dt[,grp:=rleid(dyad_id,speaker_id)]
  survey <- grep("^survey_",names(dt),value=TRUE)
  out <- dt[, c(list(text=paste(text,collapse=" "),raw_text=paste(raw_text,collapse=" "),
                    condition=condition[1L],doc_id=paste(corpus[1L],speaker_id[1L],sep="_")),
                lapply(.SD,first_known)), by=.(corpus,dyad_id,speaker_id,role,grp), .SDcols=survey]
  out[,turn_id_dyad:=seq_len(.N),by=dyad_id]
  out[,turn_id:=.I]
  dir.create(here("data",name),recursive=TRUE,showWarnings=FALSE)
  save_rds(out,here("data",name,"cleaned.rds"))
  message(name,": ",length(ids)," dyads, ",before," rows, ",nrow(dt)," retained, ",nrow(out)," merged turns.")
  rm(dt,out)
}
