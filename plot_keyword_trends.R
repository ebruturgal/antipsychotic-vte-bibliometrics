# Annual author-keyword bubble plot, analogous to Figure 4 in the supplied sample.
# Base R only. Run: Rscript R/plot_keyword_trends.R [project_directory]
# Circle AREA (not radius) is proportional to annual document frequency.
plot_keyword_trends <- function(root='.',min_documents=5L,max_keywords=20L) {
  root<-normalizePath(root,winslash='/')
  read_utf8_csv<-function(path) {
    s<-rawToChar(readBin(path,'raw',n=file.info(path)$size));Encoding(s)<-'UTF-8'
    read.csv(text=sub('^\ufeff','',s),check.names=FALSE,colClasses='character',na.strings=NULL)
  }
  clean<-function(x)trimws(gsub('[[:space:]]+',' ',x))
  ascii<-function(x)tolower(iconv(x,from='UTF-8',to='ASCII//TRANSLIT',sub=''))
  split_kw<-function(x) {z<-clean(unlist(strsplit(x,';',fixed=TRUE)));unique(z[nzchar(z)])}
  processed<-file.path(root,'data/processed/publications.csv')
  d<-read_utf8_csv(if(file.exists(processed))processed else file.path(root,'results/audit/analyzed_corpus.csv'))
  ka<-read_utf8_csv(file.path(root,'data/curation/keyword_aliases.csv'))
  stopifnot(!anyDuplicated(d$candidate_id),min_documents>=1)
  d$year<-as.integer(d$year)
  dictionary<-setNames(ka$keyword,ascii(ka$alias))
  kw<-if('author_keywords' %in% names(d))lapply(d$author_keywords,split_kw)else {
  kw<-lapply(seq_len(nrow(d)),function(i) {
    z<-unique(c(split_kw(d$author_keywords_wos[i]),split_kw(d$author_keywords_scopus[i])))
    z<-tolower(clean(z));z<-gsub('[{}\\\\]','',z)
    to<-dictionary[ascii(z)];z[!is.na(to)]<-to[!is.na(to)]
    unique(z[nzchar(z)])
  })
  kw
  }
  freq<-sort(table(unlist(kw)),decreasing=TRUE)
  # Match the existing analysis, including synonym normalization and per-paper deduplication.
  prior<-read_utf8_csv(file.path(root,'results/tables/author_keywords.csv'))
  stopifnot(setequal(prior$Keyword,names(freq)),
    all(as.numeric(prior$Documents)==as.integer(freq[prior$Keyword])))
  selected<-names(freq)[freq>=min_documents]
  selected<-selected[order(-as.integer(freq[selected]),selected)]
  selected<-head(selected,max_keywords)
  stopifnot(length(selected)>0)
  years<-seq(min(d$year),max(d$year))
  grid<-expand.grid(Year=years,Keyword=selected,stringsAsFactors=FALSE)
  grid$Documents<-vapply(seq_len(nrow(grid)),function(i) {
    sum(d$year==grid$Year[i] & vapply(kw,function(z)grid$Keyword[i] %in% z,FALSE))
  },0L)
  coverage<-data.frame(Year=years,
    All_documents=vapply(years,function(y)sum(d$year==y),0L),
    Documents_with_author_keywords=vapply(years,function(y)sum(d$year==y & lengths(kw)>0),0L))
  grid$Documents_with_author_keywords<-coverage$Documents_with_author_keywords[match(grid$Year,coverage$Year)]
  grid$Percent_keyword_available_documents<-ifelse(grid$Documents_with_author_keywords>0,
    100*grid$Documents/grid$Documents_with_author_keywords,NA_real_)
  check<-aggregate(Documents~Keyword,grid,sum)
  stopifnot(all(check$Documents==as.integer(freq[check$Keyword])),
    sum(coverage$All_documents)==nrow(d),
    sum(coverage$Documents_with_author_keywords)==sum(lengths(kw)>0),
    all(grid$Documents<=grid$Documents_with_author_keywords))
  dir.create(file.path(root,'results/tables'),recursive=TRUE,showWarnings=FALSE)
  dir.create(file.path(root,'results/figures'),recursive=TRUE,showWarnings=FALSE)
  write.csv(grid,file.path(root,'results/tables/author_keyword_annual_trends.csv'),row.names=FALSE,na='',fileEncoding='UTF-8')
  write.csv(coverage,file.path(root,'results/tables/annual_author_keyword_coverage.csv'),row.names=FALSE,fileEncoding='UTF-8')
  maxfreq<-max(grid$Documents)
  palette<-colorRampPalette(c('#A8D4E4','#20477E'))(maxfreq)
  plot_bubbles<-function() {
    layout(matrix(c(1,2),nrow=1),widths=c(5.25,1.05))
    par(mar=c(4.2,11.6,1.8,.4),mgp=c(2.6,.55,0),tcl=-.2,family='serif')
    xlo<-floor(min(years)/5)*5;xhi<-max(years)+2
    plot(NA,xlim=c(xlo,xhi),ylim=c(.4,length(selected)+.6),xaxs='i',yaxs='i',
         axes=FALSE,xlab='Publication year',ylab='')
    abline(v=seq(xlo,max(years),by=1),col='gray95',lwd=.7)
    abline(v=seq(xlo,max(years),by=5),col='gray88',lwd=.7)
    abline(h=seq_along(selected),col='gray88',lwd=.7)
    abline(v=2025.5,lty=2,col='#C56B22',lwd=.7)
    axis(1,at=seq(xlo,max(years),by=5),cex.axis=.85,gap.axis=0,lwd=.7)
    axis(2,at=rev(seq_along(selected)),labels=selected,las=1,tick=FALSE,cex.axis=.83)
    ii<-grid$Documents>0
    yy<-length(selected)-match(grid$Keyword,selected)+1
    points(grid$Year[ii],yy[ii],pch=21,cex=.85*sqrt(grid$Documents[ii]),
           bg=palette[grid$Documents[ii]],col=palette[grid$Documents[ii]],lwd=.7)
    mtext('Author keywords',side=2,line=10.1,cex=.95,font=2)
    mtext(paste0('Author keywords available for ',sum(lengths(kw)>0),' of ',nrow(d),' publications'),
          side=3,line=.25,adj=0,cex=.68)
    par(mar=c(4.2,0,1.8,.1));plot.new();plot.window(xlim=c(0,1),ylim=c(0,1))
    text(.03,.86,'2026: partial\nthrough 2 Dec',adj=c(0,1),cex=.70,col='#A45418')
    text(.03,.62,'Annual keyword\nfrequency',adj=c(0,1),font=2,cex=.74)
    lev<-sort(unique(c(1L,as.integer(round(maxfreq/2)),maxfreq)))
    yp<-seq(.49,.31,length.out=length(lev))
    points(rep(.2,length(lev)),yp,pch=21,cex=.85*sqrt(lev),bg=palette[lev],col=palette[lev],lwd=.7)
    text(.5,yp,labels=lev,adj=0,cex=.8)
  }
  stem<-file.path(root,'results/figures/Author_keyword_trends_R')
  pdf(paste0(stem,'.pdf'),width=6.3,height=5.4,family='Times',pointsize=11);plot_bubbles();dev.off()
  png(paste0(stem,'.png'),width=6.3,height=5.4,units='in',res=600,type='cairo',family='Times New Roman',pointsize=11);plot_bubbles();dev.off()
  caption<-paste0('Figure 5. Annual author-keyword trends. Data retrieved on 2 December 2026. Research on antipsychotics and venous thromboembolism from ',
    min(years),' to ',max(years),'. Keywords occurring in at least ',min_documents,' unique publications were eligible; the ',length(selected),' most frequent are displayed (maximum ',max_keywords,'; alphabetical ordering of ties). ',
    'Each circle represents the number of publications containing a keyword in a given year; circle area and color intensity indicate annual document frequency. ',
    'Synonymous author keywords were harmonized, and each keyword was counted once per publication in the deduplicated combined dataset. ',
    'Keywords Plus and Scopus Index Keywords were not included. Author keywords were available for ',sum(lengths(kw)>0),' of ',nrow(d),' publications. ',
    'All search-defined records were retained without additional content screening. 2026 is partial through 2 December 2026.')
  writeLines(caption,paste0(stem,'_caption.txt'),useBytes=TRUE)
  cat('Validated:',length(selected),'keywords; ',sum(lengths(kw)>0),'keyword-bearing documents of ',nrow(d),
      '; maximum annual frequency ',maxfreq,'; positive bubbles ',sum(grid$Documents>0),'.\n',sep='')
  invisible(grid)
}
if(sys.nframe()==0L) {
  aa<-commandArgs(trailingOnly=TRUE)
  script<-sub('^--file=','',grep('^--file=',commandArgs(),value=TRUE)[1])
  root<-if(length(aa))aa[1]else dirname(dirname(normalizePath(script,winslash='/')))
  plot_keyword_trends(root)
}
