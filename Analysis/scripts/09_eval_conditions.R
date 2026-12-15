# Secondary Welch t tests and absolute pooled Cohen's d. The manuscript ORs are in script 08.
# Use exactly the same dyad-level condition assignments as the main analysis.
means <- paste0("z_",raw_metrics)
slopes <- paste0("slope_z_",suffixes)
metrics <- list(means=means)
if (CALC_SLOPE) metrics$slopes <- slopes
features <- c("Token","Lemma","POS","GloVe")
dir.create(here("figures"),showWarnings=FALSE)
groups_for <- function(name,d) {
  if (name=="Artwalk") return(factor(d$condition,levels=c("Friends","Strangers")))
  raw <- rbindlist(lapply(processed[[name]],readRDS),use.names=TRUE,fill=TRUE)
  require_columns(raw,c("speaker_id","dyad_id","survey_dialect"),name)
  by_person <- raw[,{
    x <- trimws(as.character(survey_dialect))
    x <- unique(x[!is.na(x) & nzchar(x)])
    if(length(x)>1L) stop("Conflicting dialect values within a speaker.")
    list(dialect=x[1L])
  },by=.(dyad_id,speaker_id)]
  dialect <- by_person[,.(label=if (.N!=2L || anyNA(dialect)) NA_character_ else
    if (uniqueN(dialect)==1L) "Same Dialect" else "Diff Dialect"),by=dyad_id]
  factor(dialect$label[match(as.character(d$dyad_id),trimws(as.character(dialect$dyad_id)))],
         levels=c("Diff Dialect","Same Dialect"))
}
test_and_plot <- function(name,d,metric_set,kind) {
  group <- groups_for(name,d)
  if (all(c("Artwalk","CANDOR") %in% target_corpora)) {
    ref <- read.csv(here("data",name,paste0(tolower(name),"_results.csv")),colClasses=c(dyad_id="character"))
    from_or <- if(name=="Artwalk") ref$is_Friends else ref$is_same_dialect
    codes <- as.numeric(group==if(name=="Artwalk") "Friends" else "Same Dialect")
    expected <- from_or[match(as.character(d$dyad_id),ref$dyad_id)]
    if (!identical(codes,as.numeric(expected))) stop(name,": condition assignment differs from prediction model.")
  }
  stats <- list()
  rows <- list()
  for (m in metric_set) {
    if (!m %in% names(d)) stop("Missing metric ",m)
    x <- d[[m]]
    ok <- is.finite(x) & !is.na(group)
    a <- x[ok & group==levels(group)[1L]]
    b <- x[ok & group==levels(group)[2L]]
    n1 <- length(a)
    n2 <- length(b)
    if (min(n1,n2)<2L) stop(name,": insufficient complete observations in ",m)
    pooled <- sqrt(((n1-1)*var(a)+(n2-1)*var(b))/(n1+n2-2))
    if (!is.finite(pooled) || pooled<=0) stop(name,": no within-group variance in ",m)
    test <- t.test(a,b,var.equal=FALSE)
    p <- test$p.value
    effect <- abs(mean(a)-mean(b))/pooled
    symbol <- if (p<.001) "***" else if (p<.01) "**" else if (p<.05) "*" else if (p<.1) "\u2020" else " ns"
    lab <- paste0("d=",sprintf("%.2f",effect),symbol)
    stats[[m]] <- data.frame(Metric=m,Group1=levels(group)[1L],Group2=levels(group)[2L],
      N1=n1,N2=n2,Mean1=mean(a),Mean2=mean(b),t=unname(test$statistic),df=unname(test$parameter),
      P_Value=p,Cohens_d=effect,Label=lab)
    rows[[m]] <- data.frame(Group=group[ok], Value=x[ok],Stats_Label=lab,
      Feature=features[match(sub(".*_(token|lemma|pos|glove).*","\\1",m),suffixes)],
      Type=if(kind=="slopes") "Slope (Convergence Rate)" else if(startsWith(m,"z_c2c_")) "Macro (C2C)" else "Micro (T2T)")
  }
  tab <- bind_rows(stats)
  out <- paste0("ttest_",kind,"_",name)
  write.csv(tab,here("data",name,paste0(out,".csv")),row.names=FALSE)
  long <- bind_rows(rows)
  long$Feature <- factor(long$Feature,levels=features)
  long$Type <- factor(long$Type,levels=unique(long$Type))
  label <- long |> group_by(Type,Feature) |>
    summarise(y_pos=max(Value)+.15*diff(range(Value)),Stats_Label=Stats_Label[1L],.groups="drop")
  p <- ggplot(long,aes(Group,Value,fill=Group)) +
    geom_point(position=position_jitter(width=.2,height=0,seed=SEED_VAL),alpha=.3,size=.8,color="grey40") +
    geom_boxplot(alpha=.7,outlier.shape=NA) +
    geom_text(data=label,aes(x=1.5,y=y_pos,label=Stats_Label),inherit.aes=FALSE,
              size=3.5,color="black",vjust=1,fontface="bold") +
    facet_grid(Type~Feature,scales="free_y")+scale_fill_manual(values=c("#A6CEE3","#1F78B4"))+
    labs(title=paste(name,"-",if(name=="Artwalk") "Relationship Status" else "Dialect Homophily"),
         subtitle=if(kind=="slopes") "Convergence Rate (Slopes)" else "Average Similarity (Micro vs Macro)",
         y="Fisher-Z Score",x=NULL) + theme_classic() +
    theme(legend.position="none",strip.text=element_text(face="bold",size=10,color="black"),
          strip.background=element_rect(fill="grey90",color=NA),plot.title=element_text(hjust=.5,face="bold",size=14),
          panel.border=element_rect(color="black",fill=NA,linewidth=.5))
  ggsave(here("figures",paste0(out,".png")),plot=p,width=10,height=8,dpi=300)
}
for (name in intersect(c("Artwalk","Switchboard"),target_corpora)) {
  d <- read_score_pair(name)
  for (kind in names(metrics)) test_and_plot(name,d,metrics[[kind]],kind)
}
