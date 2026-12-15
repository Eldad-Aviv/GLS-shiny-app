# Paired, class-stratified bootstrap. Preserve the original pROC auto direction,
# recording reversals and the fixed-direction probability contrast for audit.
feature_map <- c(token="Lexical (Token)",lemma="Lexical (Lemma)",pos="Syntactic (POS)",glove="Semantic (GloVe)")
corpus_lookup <- c(Artwalk="Artwalk - Navigation Instructions", CANDOR="CANDOR - Video-Chat Mingling",
                   Switchboard="Switchboard - Telephone Conversations", LF_Podcast="Lex Fridman Podcast")
fit_auc <- function(x,y,family) {
  # Concentrated similarity scores can make the slope and intercept hard to
  # distinguish numerically. Rescale within this draw, keeping the same model,
  # observations and ordering. A constant score gives an intercept-only fit.
  spread <- stats::sd(x)
  x <- if (spread > 0) (x - mean(x)) / spread else rep(0, length(x))
  warnings <- character()
  fit <- withCallingHandlers(
    stats::glm.fit(cbind(1,x),y,family=family,control=stats::glm.control(maxit=100L)),
    warning=function(w) {
      warnings <<- unique(c(warnings,conditionMessage(w)))
      invokeRestart("muffleWarning")
    })
  if (!fit$converged || !is.finite(fit$deviance) || fit$deviance > fit$null.deviance + 1e-7 ||
      length(fit$fitted.values)!=length(y) || any(!is.finite(fit$fitted.values)))
    stop("Failed bootstrap logistic fit. ",paste(warnings,collapse=" | "))
  r <- pROC::roc(y,fit$fitted.values,levels=c(0,1),direction="auto",na.rm=FALSE,quiet=TRUE)
  # Compare against the original fitted-probability calculation. The inverse logit
  # is monotone, but extreme probabilities can round to the same floating-point value.
  # Rank logits to avoid artificial ties. Retain the original empirical direction.
  original <- as.numeric(pROC::auc(r))
  if (any(!is.finite(fit$linear.predictors))) stop("Nonfinite logit.")
  positive <- y==1
  nr <- sum(positive)
  np <- length(y)-nr
  fixed <- (sum(rank(fit$linear.predictors,ties.method="average")[positive])-nr*(nr+1)/2)/(nr*np)
  auc <- if (r$direction=="<") fixed else 1-fixed
  if (!all(is.finite(c(auc,original)))) stop("Nonfinite bootstrap AUC.")
  list(auc=auc,original=original,fixed=fixed,reversed=r$direction==">",
       diagnostic=paste(c(if(fit$rank<2L) "constant predictor",warnings),collapse=" | "))
}
run_paired_bootstrap <- function(scores,name) {
  a <- as.matrix(scores$real[raw_metrics])
  b <- as.matrix(scores$pseudo[raw_metrics])
  nr <- nrow(a)
  np <- nrow(b)
  y <- rep(1:0,c(nr,np))
  family <- binomial()
  values <- original <- fixed <- matrix(NA_real_,N_ITER,length(raw_metrics),dimnames=list(NULL,raw_metrics))
  reversed <- matrix(FALSE,N_ITER,length(raw_metrics))
  issues <- list()
  set.seed(SEED_VAL)
  for (i in seq_len(N_ITER)) {
    ir <- sample.int(nr,nr,replace=TRUE)
    ip <- sample.int(np,np,replace=TRUE)
    x <- rbind(a[ir,,drop=FALSE],b[ip,,drop=FALSE])
    for (j in seq_along(raw_metrics)) {
      z <- tryCatch(fit_auc(x[,j],y,family),error=function(e)
        stop(name,", bootstrap ",i,", ",raw_metrics[j],": ",conditionMessage(e),call.=FALSE))
      values[i,j] <- z$auc
      fixed[i,j] <- z$fixed
      original[i,j] <- z$original
      reversed[i,j] <- z$reversed
      if (nzchar(z$diagnostic)) issues[[length(issues)+1L]] <- data.frame(
        Corpus=name,Iteration=i,Metric=raw_metrics[j],Diagnostic=z$diagnostic)
    }
    if (i%%250L==0L) message(name,": ",i," / ",N_ITER," bootstrap iterations")
  }
  if (any(!is.finite(values))) stop(name,": incomplete bootstrap matrix.")
  if (length(issues)) message(name,": ",length(issues)," logistic diagnostics logged in bootstrap_diagnostics.csv.")
  corrections <- abs(values-original)
  save_rds(list(auc=values,auc_response=original,auc_probability_direction=fixed,direction_reversed=reversed,
                n_real=nr,n_pseudo=np,seed=SEED_VAL),here("data",name,"bootstrap_auc.rds"))
  dif <- values[,5:8,drop=FALSE]-values[,1:4,drop=FALSE]
  old <- original[,5:8,drop=FALSE]-original[,1:4,drop=FALSE]
  long <- data.frame(Dataset=name,Iteration=rep(seq_len(N_ITER),each=4L),
                     type=rep(suffixes,times=N_ITER),AUC_Diff=as.vector(t(dif)),
                     AUC_Diff_response=as.vector(t(old)))
  list(dif=long,issues=bind_rows(issues),
       directions=data.frame(Corpus=name,Metric=raw_metrics,Reverse_count=colSums(reversed),
                             Changed_by_logit_ranking=colSums(corrections>1e-12),
                             Max_change=apply(corrections,2,max),Iterations=N_ITER))
}
run_one <- function(name) run_paired_bootstrap(auc_inputs(name),name)
res <- if (workers>1L) parallel::mclapply(target_corpora,run_one,
          mc.cores=min(workers,length(target_corpora)),mc.set.seed=FALSE) else lapply(target_corpora,run_one)
if (any(!vapply(res,function(z) is.list(z) && is.data.frame(z$dif),logical(1))))
  stop("Bootstrap worker failure. Check the preceding diagnostic.")
issues <- bind_rows(data.frame(Corpus=character(),Iteration=integer(),Metric=character(),Diagnostic=character()),
                    bind_rows(lapply(res,function(r) r$issues)))
write.csv(issues,here("data","bootstrap_diagnostics.csv"),row.names=FALSE)
write.csv(bind_rows(lapply(res,function(r) r$directions)),here("data","bootstrap_directions.csv"),row.names=FALSE)
final_df <- as.data.table(bind_rows(lapply(res,function(r) r$dif)))
final_df[,Feature:=factor(feature_map[type],levels=rev(unname(feature_map)))]
final_df[,Dataset:=factor(corpus_lookup[Dataset],levels=unname(corpus_lookup[names(corpus_lookup) %in% target_corpora]))]
if (anyNA(final_df) || nrow(final_df)!=length(target_corpora)*4L*N_ITER) stop("Invalid bootstrap results.")
save_rds(final_df,here("data","bootstrap_results_full.rds"))
p <- ggplot(final_df,aes(x=AUC_Diff,y=Feature,fill=Dataset,group=interaction(Feature,Dataset))) +
  ggridges::geom_density_ridges(alpha=.6,scale=1.1,quantile_lines=TRUE,quantiles=2,
                                color="black",linewidth=.3) +
  geom_vline(xintercept=0,linetype="dotted",color="black",linewidth=.8) +
  scale_fill_brewer(palette="Set3") +
  labs(x=expression(Delta~AUC~(AUC[C2C]-AUC[T2T])),y=NULL,fill=NULL) +
  guides(fill=guide_legend(nrow=1,direction="horizontal",byrow=TRUE)) +
  theme_minimal(base_family="sans",base_size=14) +
  theme(legend.position="bottom",legend.direction="horizontal",legend.justification="center",
        legend.box.spacing=grid::unit(10,"pt"),legend.key.width=grid::unit(.55,"cm"),
        legend.text=element_text(size=9.5),panel.grid.minor=element_blank(),
        axis.text.y=element_text(face="bold",color="grey30"))
# Use an explicit device when measuring the legend in batch mode.
build_grob <- function(p) {
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  ggplotGrob(p)
}
fig <- build_grob(p)
boxes <- grep("^guide-box",fig$layout$name)
active <- boxes[vapply(fig$grobs[boxes],inherits,logical(1),what="gtable")]
xlab <- which(fig$layout$name=="xlab-b")
if (length(active)!=1L || length(xlab)!=1L || fig$layout$t[active]<=fig$layout$b[xlab])
  stop("Legend missing or not below x-axis.")
ggsave(here("data","auc_diff_ridges_bottom.png"),plot=fig,width=12,height=6,units="in",dpi=300,bg="white")
ggsave(here("data","auc_diff_ridges_bottom.pdf"),plot=fig,width=12,height=6,units="in",
       device=grDevices::cairo_pdf,bg="white")
if (interactive()) {grid::grid.newpage();grid::grid.draw(fig)}
