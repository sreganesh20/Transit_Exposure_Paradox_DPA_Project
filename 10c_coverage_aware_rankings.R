# Step 10C: coverage-aware circular station rankings
local({
  library(data.table)
  library(sf)
  start <- Sys.time()
  paths <- c(rankings='data/processed/station_crime_ridership_2024.csv',
             stations='data/processed/cta_station_ridership_2024.csv',
             crimes='data/processed/chicago_crimes_2024_clean.csv',
             boundary='data/Boundaries_-_City_20261121.geojson')
  out <- Sys.getenv('RANK_OUTPUT_DIR', 'outputs/10c_coverage_aware_rankings')
  stopifnot(all(file.exists(paths)))
  if (dir.exists(out) && length(list.files(out, all.files=TRUE, no..=TRUE))) stop('Output directory is not empty: ',out)
  x <- fread(paths[['rankings']]); s <- fread(paths[['stations']]); cdata <- fread(paths[['crimes']])
  radii <- c(250L,500L,750L)
  stopifnot(nrow(x)==426L,nrow(s)==144L,nrow(cdata)==256583L,
            !anyDuplicated(s$station_id),!anyDuplicated(x[,.(station_id,query_radius_m)]),
            identical(sort(unique(x$query_radius_m)),radii))
  s <- s[is.finite(latitude)&is.finite(longitude)&is.finite(total_entries_2024)&total_entries_2024>0]
  stopifnot(nrow(s)==142L, all(is.finite(cdata$latitude)),all(is.finite(cdata$longitude)))
  for (r in radii) stopifnot(setequal(x[query_radius_m==r,station_id],s$station_id))
  m <- match(x$station_id,s$station_id)
  stopifnot(all(x$total_entries_2024==s$total_entries_2024[m]),all(x$days_reported==s$days_reported[m]),
            max(abs(x$latitude-s$latitude[m]))<1e-10,max(abs(x$longitude-s$longitude[m]))<1e-10)
  x[, ratio_check := 1e5*reported_crimes_2024/total_entries_2024]
  stopifnot(max(abs(x$ratio_check-x$crimes_per_100k_entries))<1e-8)
  for (r in radii) {
    d <- x[query_radius_m==r]
    stopifnot(all(rank(-d$reported_crimes_2024,ties.method='min')==d$raw_count_rank),
              all(rank(-d$crimes_per_100k_entries,ties.method='min')==d$activity_adjusted_rank))
  }
  cat('PASS: original inputs and rankings\n')
  b <- st_union(st_make_valid(st_transform(st_read(paths[['boundary']],quiet=TRUE),26916)))
  stopifnot(length(b)==1L,all(st_is_valid(b)),!any(st_is_empty(b)))
  sg <- st_transform(st_as_sf(s,coords=c('longitude','latitude'),crs=4326),26916)
  cg <- st_transform(st_as_sf(cdata,coords=c('longitude','latitude'),crs=4326),26916)
  geom <- rbindlist(lapply(radii,function(r){
    circles <- st_buffer(st_geometry(sg),dist=r,nQuadSegs=30)
    hits <- st_intersects(circles,st_geometry(cg))
    area <- as.numeric(st_area(circles))
    inside <- vapply(seq_along(circles),function(i){
      z <- st_intersection(circles[i],b)
      sum(as.numeric(st_area(z)))
    },numeric(1))
    stopifnot(all(inside>=0),all(inside<=area+1e-5))
    d <- data.table(station_id=s$station_id,query_radius_m=r,buffer_area_m2=area,inside_area_m2=inside,
                    coverage_pct=pmin(100,100*inside/area),reconstructed_count=lengths(hits))
    for (type in c('THEFT','ROBBERY','BATTERY','ASSAULT')) d[,(paste0('reconstructed_',tolower(type))):=vapply(hits,function(i)sum(cdata$primary_type[i]==type,na.rm=TRUE),integer(1))]
    cat('Computed radius',r,'m\n'); d
  }))
  x <- merge(x,geom,by=c('station_id','query_radius_m'),sort=FALSE)
  stopifnot(nrow(x)==426L,all(x$reported_crimes_2024==x$reconstructed_count))
  for (type in c('theft','robbery','battery','assault')) stopifnot(all(x[[paste0(type,'_2024')]]==x[[paste0('reconstructed_',type)]]))
  cat('PASS: all original total and category counts reconstructed\n')
  x[, eligible := coverage_pct>=99.99]
  x[, coverage_status := fifelse(eligible,'near_complete',fifelse(coverage_pct<=0.0001,'outside','partial'))]
  x[, common_eligible := all(eligible),by=station_id]
  x[, full_year := days_reported==366L]
  coverage <- x[,.(stations=.N,eligible=sum(eligible),partial=sum(coverage_status=='partial'),outside=sum(coverage_status=='outside'),mean_coverage=mean(coverage_pct),common_eligible=sum(common_eligible),eligible_full_year=sum(eligible&full_year)),by=query_radius_m]
  populations <- list(original=x,coverage_aware=x[eligible == TRUE],common=x[common_eligible == TRUE],coverage_full_year=x[eligible&full_year],common_full_year=x[common_eligible&full_year],original_full_year=x[full_year == TRUE])
  rankings <- rbindlist(lapply(names(populations),function(p){
    d <- copy(populations[[p]])
    stopifnot(all(radii %in% d$query_radius_m),all(d[,.N,by=query_radius_m]$N>=10L))
    d[, `:=`(raw_rank=rank(-reported_crimes_2024,ties.method='min'),adjusted_rank=rank(-crimes_per_100k_entries,ties.method='min')),by=query_radius_m]
    d[, `:=`(population=p,adjusted_minus_raw_rank=adjusted_rank-raw_rank)]
    d[, absolute_rank_shift:=abs(adjusted_minus_raw_rank)]
    d
  }))
  stopifnot(all(rankings[population=='original',raw_rank==raw_count_rank]),all(rankings[population=='original',adjusted_rank==activity_adjusted_rank]))
  within <- rankings[,.(stations=.N,spearman_raw_vs_adjusted=cor(raw_rank,adjusted_rank,method='spearman'),median_absolute_rank_shift=as.numeric(median(absolute_rank_shift)),mean_absolute_rank_shift=mean(absolute_rank_shift),stations_shifted_20_or_more_places=sum(absolute_rank_shift>=20),zero_crime_station_queries=sum(reported_crimes_2024==0)),by=.(population,query_radius_m)]
  top10 <- function(d,col) head(d[order(d[[col]],station_id),station_id],10L)
  across <- rbindlist(lapply(c('original','common','common_full_year','original_full_year'),function(p){
    rbindlist(lapply(combn(radii,2,simplify=FALSE),function(pair){
      a <- rankings[population==p & query_radius_m==pair[1]][order(station_id)]
      z <- rankings[population==p & query_radius_m==pair[2]][order(station_id)]
      stopifnot(identical(a$station_id,z$station_id))
      raw <- length(intersect(top10(a,'raw_rank'),top10(z,'raw_rank')))
      adj <- length(intersect(top10(a,'adjusted_rank'),top10(z,'adjusted_rank')))
      data.table(population=p,radius_a_m=pair[1],radius_b_m=pair[2],stations=nrow(a),spearman_raw_count_ranks=cor(a$raw_rank,z$raw_rank,method='spearman'),spearman_adjusted_ranks=cor(a$adjusted_rank,z$adjusted_rank,method='spearman'),raw_top10_overlap=raw,adjusted_top10_overlap=adj,raw_top10_jaccard=raw/(20-raw),adjusted_top10_jaccard=adj/(20-adj))
    }))
  }))
  comparison <- rankings[population=='coverage_aware',.(station_id,station_name,query_radius_m,coverage_pct,days_reported,original_raw_rank=raw_count_rank,original_adjusted_rank=activity_adjusted_rank,corrected_raw_rank=raw_rank,corrected_adjusted_rank=adjusted_rank,original_shift=activity_adjusted_rank-raw_count_rank,corrected_shift=adjusted_minus_raw_rank)]
  comparison[, shift_difference:=corrected_shift-original_shift]
  top <- rankings[, { a <- .SD[order(raw_rank,station_id)][1:10]; z <- .SD[order(adjusted_rank,station_id)][1:10]; rbind(data.table(metric='raw',position=1:10,station_id=a$station_id,station_name=a$station_name,rank=a$raw_rank),data.table(metric='adjusted',position=1:10,station_id=z$station_id,station_name=z$station_name,rank=z$adjusted_rank)) },by=.(population,query_radius_m)]
  stopifnot(nrow(within)==18L,nrow(across)==12L,nrow(top)==360L,all(is.finite(within$spearman_raw_vs_adjusted)))
  dir.create(out,recursive=TRUE,showWarnings=FALSE)
  save <- function(d,n) fwrite(d,file.path(out,paste0(n,'.csv')),eol='\n')
  save(x,'circle_coverage');save(coverage,'coverage_summary');save(rankings,'station_rankings');save(within,'within_radius_metrics');save(across,'cross_radius_metrics');save(comparison,'rank_comparison');save(top,'top10_rankings');save(x[eligible == FALSE],'excluded_buffers');save(x[full_year == FALSE],'incomplete_reporting')
  png(file.path(out,'coverage_by_radius.png'),width=1200,height=800,res=120)
  par(mar=c(5,5,5,2)); barplot(t(as.matrix(coverage[,.(eligible,partial,outside)])),names.arg=coverage$query_radius_m,col=c('#287D8E','#E6A23C','#777777'),ylim=c(0,160),xlab='Circle radius (m)',ylab='Stations',main='Circular geographic coverage');legend('top',legend=c('Near complete','Partial','Outside'),fill=c('#287D8E','#E6A23C','#777777'),horiz=TRUE,bty='n');dev.off()
  png(file.path(out,'rank_comparison_500m.png'),width=1500,height=750,res=120)
  par(mfrow=c(1,2),mar=c(5,5,4,2));for(p in c('original','coverage_aware')){d<-rankings[population==p&query_radius_m==500];plot(d$raw_rank,d$adjusted_rank,pch=19,col='#287D8E',xlim=c(1,nrow(d)),ylim=c(nrow(d),1),xlab='Raw count rank',ylab='Activity-adjusted rank',main=paste(p,'(n =',nrow(d),')'));abline(0,1,lty=2,col='grey50')};dev.off()
  png(file.path(out,'cross_radius_stability.png'),width=1400,height=800,res=120)
  par(mar=c(7,5,4,2));d<-across[population %in% c('original','common','common_full_year')];mat<-dcast(d,radius_a_m+radius_b_m~population,value.var='spearman_adjusted_ranks');barplot(t(as.matrix(mat[,.(original,common,common_full_year)])),beside=TRUE,names.arg=paste(mat$radius_a_m,mat$radius_b_m,sep=' / '),col=c('#777777','#287D8E','#E6A23C'),ylim=c(0,1.15),ylab='Spearman correlation',xlab='Radius pair (m)',main='Activity-adjusted rank stability');legend('top',legend=c('Original','Common eligible','Common full-year'),fill=c('#777777','#287D8E','#E6A23C'),horiz=TRUE,bty='n');dev.off()
  save(data.table(input=names(paths),path=unname(paths),bytes=file.info(paths)$size,md5=unname(tools::md5sum(paths))),'input_manifest')
  save(data.table(timestamp=as.character(start),runtime_seconds=as.numeric(difftime(Sys.time(),start,units='secs')),coverage_threshold_pct=99.99,crs=26916,buffer_nQuadSegs=30,script_md5=unname(tools::md5sum('10c_coverage_aware_rankings.R'))),'run_metadata')
  writeLines(c('Step 10C: descriptive station-query ranking sensitivity','Near-complete coverage means >=99.99% of polygon area inside the 2026 Chicago boundary proxy.','Original observed counts are retained; no missing crimes are imputed.','Full-year sensitivity uses 366 reporting days; this does not establish continuous station operation.','Ranks use minimum ties; top ten uses station ID to break ties.','Common populations are reranked at each radius.','Counts can overlap across stations; entries are not person-time or individual crime risk.','Same-year descriptive analysis; no causal or forecasting interpretation.','Absolute rank shifts depend on population size.'),file.path(out,'interpretation.txt'),useBytes=TRUE)
  writeLines(capture.output(sessionInfo()),file.path(out,'session_info.txt'),useBytes=TRUE)
  files <- list.files(out,full.names=TRUE)
  save(data.table(file=basename(files),bytes=file.info(files)$size,md5=unname(tools::md5sum(files))),'output_manifest')
  manifest <- fread(file.path(out,'output_manifest.csv'))
  stopifnot(all(unname(tools::md5sum(file.path(out,manifest$file)))==manifest$md5),all(file.info(file.path(out,manifest$file))$size==manifest$bytes))
  cat('\nPASS: output manifest\n');print(coverage);print(within);print(across)
  cat('\nCOMPLETE:',length(list.files(out)),'files;',round(as.numeric(difftime(Sys.time(),start,units='secs')),2),'seconds\n')
})
