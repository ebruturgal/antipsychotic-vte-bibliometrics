# Annual output and publication-cohort citation totals; base R only.
# Standalone: Rscript R/plot_temporal_trends.R [project_directory]
# TC is the cumulative exported citation count, not citations received in a year.
plot_temporal_trends <- function(root='.') {
  root <- normalizePath(root,winslash='/')
  path <- file.path(root,'data/processed/publications.csv')
  if(!file.exists(path))path<-file.path(root,'results/audit/analyzed_corpus.csv')
  txt <- rawToChar(readBin(path,'raw',n=file.info(path)$size));Encoding(txt)<-'UTF-8'
  d <- read.csv(text=sub('^\ufeff','',txt),check.names=FALSE,stringsAsFactors=FALSE)
  stopifnot(!anyDuplicated(d$candidate_id),all(c('year','TC_WoS','TC_Scopus') %in% names(d)))
  for(k in c('year','TC_WoS','TC_Scopus'))d[[k]]<-as.numeric(d[[k]])
  stopifnot(all(d$TC_WoS[!is.na(d$TC_WoS)]>=0),all(d$TC_Scopus[!is.na(d$TC_Scopus)]>=0))
  years <- seq(min(d$year),max(d$year))
  a <- do.call(rbind,lapply(years,function(y) {
    z<-d[d$year==y,,drop=FALSE]
    nw<-sum(!is.na(z$TC_WoS));ns<-sum(!is.na(z$TC_Scopus))
    data.frame(Year=y,Combined_documents=nrow(z),WoS_documents=nw,Scopus_documents=ns,
      WoS_cohort_total_citations=if(nw)sum(z$TC_WoS,na.rm=TRUE)else NA_real_,
      Scopus_cohort_total_citations=if(ns)sum(z$TC_Scopus,na.rm=TRUE)else NA_real_)
  }))
  stopifnot(sum(a$Combined_documents)==nrow(d),
    sum(a$WoS_cohort_total_citations,na.rm=TRUE)==sum(d$TC_WoS,na.rm=TRUE),
    sum(a$Scopus_cohort_total_citations,na.rm=TRUE)==sum(d$TC_Scopus,na.rm=TRUE),
    all(is.na(a$WoS_cohort_total_citations)==(a$WoS_documents==0)),
    all(is.na(a$Scopus_cohort_total_citations)==(a$Scopus_documents==0)))
  write.csv(a,file.path(root,'results/tables/annual_publication_cohort_citations.csv'),row.names=FALSE,na='',fileEncoding='UTF-8')
  figdir<-file.path(root,'results/figures');dir.create(figdir,recursive=TRUE,showWarnings=FALSE)
  draw_plot<-function() {
    par(mfrow=c(3,1),mar=c(2.6,4.5,2.2,.8),oma=c(1.1,0,.2,0),mgp=c(2.7,.7,0),tcl=-.25,
        family='serif',las=1,cex.axis=.85,cex.lab=.93)
    xx<-range(years)+c(-.6,.6);ticks<-years[years%%5==0]
    panel<-function(y,letter,heading,ylab,col,n) {
      ymax<-max(y,na.rm=TRUE);if(!is.finite(ymax)||ymax<=0)ymax<-1
      plot(years,y,type='n',xlim=xx,ylim=c(0,ymax*1.09),xaxs='i',yaxs='i',
           axes=FALSE,xlab='',ylab=ylab)
      yt<-pretty(c(0,ymax),n=4);yt<-yt[yt>=0 & yt<=ymax*1.09]
      abline(h=yt,col='gray90',lwd=.5)
      ok<-!is.na(y);rect(years[ok]-.32,0,years[ok]+.32,y[ok],col=ifelse(years[ok]==2026,'#C56B22',col),border=NA)
      abline(v=2025.5,lty=2,col='#C56B22',lwd=.7)
      # Covered cohorts with zero citations remain explicit, rather than missing.
      zero<-ok & y==0;if(any(zero))points(years[zero],y[zero],pch=16,cex=.35,col=col)
      axis(1,at=ticks);axis(2,at=yt);box(bty='l',lwd=.75)
      mtext(paste(letter,heading),side=3,line=.7,adj=0,font=2,cex=.95)
      mtext(paste0('Indexed documents: n = ',format(n,big.mark=',')),side=3,line=.7,adj=1,cex=.7)
    }
    panel(a$Combined_documents,'A','Annual publication output','Publications','#233B57',nrow(d))
    panel(a$WoS_cohort_total_citations,'B','Web of Science','Cumulative citations','#426B84',sum(!is.na(d$TC_WoS)))
    panel(a$Scopus_cohort_total_citations,'C','Scopus','Cumulative citations','#658075',sum(!is.na(d$TC_Scopus)))
    mtext('Publication year',side=1,outer=TRUE,line=0,cex=.95)
  }
  stem<-file.path(figdir,'Figure2_temporal_trends')
  pdf(paste0(stem,'.pdf'),width=6.3,height=7.2,family='Times',pointsize=11);draw_plot();dev.off()
  png(paste0(stem,'.png'),width=6.3,height=7.2,units='in',res=600,type='cairo',family='Times New Roman',pointsize=11);draw_plot();dev.off()
  caption<-paste0('Supplementary Figure S1. Temporal patterns in publication output and publication-cohort citation counts. Data retrieved on 2 December 2026. ',
    '(A) Annual number of unique publications on antipsychotics and venous thromboembolism in the deduplicated combined dataset. ',
    '(B) Total Web of Science citations aggregated by publication year. ',
    '(C) Total Scopus citations aggregated by publication year. ',
    'Citation counts represent the cumulative citations recorded in the supplied exports for publications within each publication-year cohort; ',
    'they do not represent citations received during that calendar year. ',
    'Citation counts were aggregated separately within each database and were not summed across databases. ',
    'Cohorts without database coverage are missing rather than zero. ',
    'The figure is based on the ',nrow(d),'-publication search-defined corpus. Orange marks partial 2026 through 2 December; it is not a complete annual total.')
  writeLines(caption,file.path(figdir,'Figure2_temporal_trends_caption.txt'),useBytes=TRUE)
  cat('Temporal panels validated:',nrow(d),'combined;',sum(!is.na(d$TC_WoS)),'WoS;',sum(!is.na(d$TC_Scopus)),'Scopus.\n')
  invisible(a)
}
if(sys.nframe()==0L) {
  aa<-commandArgs(trailingOnly=TRUE)
  script<-sub('^--file=','',grep('^--file=',commandArgs(),value=TRUE)[1])
  pp<-if(length(aa))aa[1]else dirname(dirname(normalizePath(script,winslash='/')))
  plot_temporal_trends(pp)
}
