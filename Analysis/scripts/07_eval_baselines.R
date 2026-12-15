# Empirical, in-sample AUCs of the raw average similarities.
# Save the selected pROC direction so it is auditable, including for features near chance.
feature_map <- c(token="Lexical (Token)",lemma="Lexical (Lemma)",pos="Syntactic (POS)",glove="Semantic (GloVe)")
diagnostics <- list()
tables <- lapply(target_corpora,function(name) {
  scores <- auc_inputs(name)
  y <- rep(1:0,c(nrow(scores$real),nrow(scores$pseudo)))
  joined <- rbind(scores$real[raw_metrics],scores$pseudo[raw_metrics])
  auc <- vapply(raw_metrics,function(m) {
    x <- joined[[m]]
    r <- pROC::roc(y,x,levels=c(0,1),direction="auto",quiet=TRUE,na.rm=FALSE)
    result <- as.numeric(pROC::auc(r))
    if (!is.finite(result)) stop(name,": no valid AUC for ",m)
    diagnostics[[length(diagnostics)+1L]] <<- data.frame(Corpus=name,Metric=m,
      N_real=sum(y==1L),N_pseudo=sum(y==0L),Direction=r$direction,Constant=length(unique(x))==1L,
      AUC_higher_is_real=if (r$direction=="<") result else 1-result)
    result
  },numeric(1))
  data.frame(Corpus=name,Feature=unname(feature_map),`T2T (Micro)`=unname(auc[1:4]),
             `C2C (Macro)`=unname(auc[5:8]),Diff=unname(auc[5:8]-auc[1:4]),check.names=FALSE)
})
tab <- do.call(rbind,tables)
tab <- tab[order(tab$Corpus,tab$Feature,method="radix"),]
write.csv(tab,here("data","auc_publication_table.csv"),row.names=FALSE)
write.csv(do.call(rbind,diagnostics),here("data","auc_diagnostics.csv"),row.names=FALSE)
summary_table <- do.call(rbind,lapply(3:4,function(j) {
  x <- tab[[j]]
  data.frame(Method=names(tab)[j],N=length(x),Minimum=min(x),Maximum=max(x),Mean=mean(x),
             Sample_SD=sd(x),Population_SD=sqrt(mean((x-mean(x))^2)))
}))
write.csv(summary_table,here("data","auc_summary.csv"),row.names=FALSE)
print(summary_table)
