local({
 library(data.table)
 start <- Sys.time()
 p <- 'outputs/09a_ml_framework_full'
 out <- Sys.getenv('BIAS_OUTPUT_DIR','outputs/10d_count_bias_robustness')
 stopifnot(!dir.exists(out) || length(list.files(out,all.files=TRUE,no..=TRUE))==0L)
 files <- file.path(p,c('final_predictions.csv','cv_oof_predictions.csv','final_metrics.csv','cv_metrics.csv','run_metadata.csv'))
 stopifnot(all(file.exists(files)))
 a <- fread(files[1]); cv <- fread(files[2]); fm <- fread(files[3]); cm <- fread(files[4]); meta <- fread(files[5])
 a <- a[eligible_full_coverage == TRUE]
 models <- c('LM-A','LM-B','GAM-A','GAM-B','RF-A','RF-B')
 stopifnot(setequal(a$model,models),setequal(cv$model,models),!anyDuplicated(a[,.(query_id,model)]),!anyDuplicated(cv[,.(query_id,model)]),!any(cv$query_id %in% a$query_id))
 stopifnot(all(cv[,.N,by=model]$N==meta$training_queries),all(a[,.N,by=query_id]$N==6L),all(cv[,.N,by=query_id]$N==6L))
 for(d in list(a,cv)) {
  stopifnot(all(is.finite(d$actual_count)),all(is.finite(d$predicted_log)),all(is.finite(d$predicted_count)),all(d$actual_count>=0),all(d$predicted_count>=0),isTRUE(all.equal(d$actual_log,log1p(d$actual_count),tolerance=1e-8)),isTRUE(all.equal(d$predicted_count,expm1(d$predicted_log),tolerance=1e-8)))
  stopifnot(all(d[,.(ok=uniqueN(actual_count)==1L),by=query_id]$ok))
 }
 reconcile <- function(d,ref,keys) {
  z <- d[,.(n=.N,log_mae=mean(abs(predicted_log-actual_log)),log_rmse=sqrt(mean((predicted_log-actual_log)^2)),count_mae=mean(abs(predicted_count-actual_count)),count_rmse=sqrt(mean((predicted_count-actual_count)^2))),by=keys]
  j <- merge(z,ref,by=keys,suffixes=c('_new','_ref'))
  stopifnot(nrow(j)==nrow(z),nrow(j)==nrow(ref))
  for(k in c('n','log_mae','log_rmse','count_mae','count_rmse')) stopifnot(isTRUE(all.equal(j[[paste0(k,'_new')]],j[[paste0(k,'_ref')]],tolerance=1e-8)))
 }
 reconcile(a,fm,c('workload','model')); reconcile(cv,cm,'model')
 cat('PASS: archived metrics and prediction integrity\n')
 factors <- cv[,.(n=.N,smear=mean(exp(actual_log-predicted_log)),mean_log_residual=mean(actual_log-predicted_log)),by=model]
 fold_factors <- cv[,.(n=.N,smear=mean(exp(actual_log-predicted_log))),by=.(model,fold_id)]
 stopifnot(all(is.finite(factors$smear)),all(factors$smear>0))
 a <- merge(a,factors[,.(model,smear)],by='model')
 a[,corrected_count:=pmax(0,exp(predicted_log)*smear-1)]
 stopifnot(all(is.finite(a$corrected_count)))
 a[,count_band:=cut(actual_count,breaks=c(-1,0,100,500,1000,5000,Inf),labels=c('0','1-100','101-500','501-1000','1001-5000','5001+'))]
 long <- melt(a,id.vars=c('query_id','workload','model','actual_count','count_band'),measure.vars=c('predicted_count','corrected_count'),variable.name='method',value.name='prediction')
 long[,error:=prediction-actual_count]
 summarize <- function(d,keys) d[,.(n=.N,mean_actual=mean(actual_count),mean_prediction=mean(prediction),bias=mean(error),median_error=as.numeric(median(error)),mae=mean(abs(error)),rmse=sqrt(mean(error^2)),relative_bias_pct=if(sum(actual_count)>0) 100*sum(error)/sum(actual_count) else NA_real_,over_pct=100*mean(error>1e-8),under_pct=100*mean(error< -1e-8),equal_pct=100*mean(abs(error)<=1e-8)),by=keys]
 overall <- summarize(long,c('workload','model','method'))
 bands <- summarize(long,c('workload','model','method','count_band'))
 stopifnot(all(abs(overall$over_pct+overall$under_pct+overall$equal_pct-100)<1e-8))
 comparison <- dcast(overall,workload+model~method,value.var=c('bias','mae','rmse','relative_bias_pct'))
 comparison[,mae_improvement_pct:=100*(mae_predicted_count-mae_corrected_count)/mae_predicted_count]
 comparison[,rmse_improvement_pct:=100*(rmse_predicted_count-rmse_corrected_count)/rmse_predicted_count]
 # Calibration bins based on predictions, not outcomes; equal-width log-scale bins.
 long[,prediction_band:=cut(log1p(prediction),breaks=c(-Inf,2,4,6,8,10,Inf),include.lowest=TRUE)]
 calibration <- summarize(long,c('workload','model','method','prediction_band'))
 dir.create(out,recursive=TRUE,showWarnings=FALSE)
 tables <- list(smearing_factors=factors,fold_smearing_factors=fold_factors,overall_bias=overall,count_band_metrics=bands,correction_comparison=comparison,calibration_bins=calibration)
 for(nm in names(tables)) fwrite(tables[[nm]],file.path(out,paste0(nm,'.csv')))
 for(w in unique(overall$workload)) {
  z <- overall[workload==w]; mat <- dcast(z,model~method,value.var='bias'); m <- as.matrix(mat[,.(predicted_count,corrected_count)]); rownames(m)<-mat$model
  png(file.path(out,paste0('bias_',w,'.png')),width=1200,height=800,res=120)
  par(mar=c(5,5,5,2)); barplot(t(m),beside=TRUE,col=c('#287888','#E6A43E'),ylab='Mean signed count error',main=w,ylim=range(c(0,m))*1.2); abline(h=0); legend('top',inset=c(0,-.08),xpd=NA,horiz=TRUE,bty='n',legend=c('Archived','Smearing sensitivity'),fill=c('#287888','#E6A43E')); dev.off()
 }
 fwrite(data.table(file=files,bytes=file.info(files)$size,md5=unname(tools::md5sum(files))),file.path(out,'input_manifest.csv'))
 fwrite(data.table(timestamp=as.character(Sys.time()),runtime_seconds=as.numeric(difftime(Sys.time(),start,units='secs')),script_md5=unname(tools::md5sum('10d_count_bias_robustness.R'))),file.path(out,'run_metadata.csv'))
 writeLines(capture.output(sessionInfo()),file.path(out,'session_info.txt'))
 writeLines(c('Exploratory count-scale sensitivity; archived predictions unchanged.','Smearing factors estimated from pooled training OOF residuals after tuning; not independent calibration.','Spatial overlap and workload shift limit generalization. Global smearing assumes transferable residual distribution; not guaranteed to improve MAE or RMSE.','Count bands are descriptive outcome strata; prediction bins are fixed log1p intervals. No new inferential claims or retraining.'),file.path(out,'interpretation.txt'))
 f <- list.files(out,full.names=TRUE); fwrite(data.table(file=basename(f),bytes=file.info(f)$size,md5=unname(tools::md5sum(f))),file.path(out,'output_manifest.csv'))
 print(factors); print(comparison); cat('COMPLETE:',length(list.files(out)),'files\n')
})
