# Reproduce the reported bibliometrics and figures without licensed
# source exports or full abstracts. Run from the package root:
#   source('R/reproduce_from_processed.R')
options(stringsAsFactors=FALSE,scipen=12,encoding='UTF-8')
try(Sys.setlocale('LC_CTYPE','English_United States.utf8'),silent=TRUE)
read_csv<-function(path) {
 txt<-rawToChar(readBin(path,'raw',n=file.info(path)$size));Encoding(txt)<-'UTF-8'
 read.csv(text=sub('^\ufeff','',txt),check.names=FALSE,colClasses='character',na.strings=NULL)
}
write_csv<-function(d,path)write.csv(d,path,row.names=FALSE,na='',fileEncoding='UTF-8')
split_items<-function(z){if(is.na(z)||!nzchar(z))return(character());unique(trimws(strsplit(z,';',fixed=TRUE)[[1]]))}
ascii<-function(x) {
 x<-chartr('ıİşŞğĞüÜöÖçÇ','iIsSgGuUoOcC',x)
 z<-iconv(x,from='UTF-8',to='ASCII//TRANSLIT',sub='');z[is.na(z)]<-'';tolower(z)
}
for(p in c('results/tables','results/audit','results/figures'))dir.create(p,recursive=TRUE,showWarnings=FALSE)
M<-read_csv('data/processed/publications.csv');N<-nrow(M);M$year<-as.integer(M$year)
for(k in c('TC_WoS','TC_Scopus'))M[[k]]<-suppressWarnings(as.numeric(M[[k]]))
stopifnot(N==1321,!anyDuplicated(M$candidate_id),all(M$year<=2026))
countries<-lapply(M$countries,split_items);countries_w<-lapply(M$countries_wos,split_items);countries_s<-lapply(M$countries_scopus,split_items)
nc<-lengths(countries);mapped<-sum(nc>0);country_names<-sort(unique(unlist(countries)))
CT<-do.call(rbind,lapply(country_names,function(cc){ii<-vapply(countries,function(z)cc %in% z,FALSE)
 data.frame(Country=cc,Publications=sum(ii),Percent_all_documents=100*sum(ii)/N,
  SCP=sum(ii & nc==1),MCP=sum(ii & nc>1),Fractional_publications=sum(1/nc[ii]),Fractional_percent_mapped=100*sum(1/nc[ii])/mapped)}))
CT<-CT[order(-CT$Publications,CT$Country),];rownames(CT)<-NULL
write_csv(CT,'results/tables/countries.csv')
write_csv(data.frame(candidate_id=M$candidate_id,countries=M$countries,n_countries=nc),'results/audit/document_countries.csv')
authors<-lapply(M$author_ids,split_items);ap<-sort(table(unlist(authors)),decreasing=TRUE)
al<-read_csv('data/processed/author_labels.csv');stopifnot(all(names(ap) %in% al$Author_ID))
AU<-data.frame(Author_ID=names(ap),Author=al$Author[match(names(ap),al$Author_ID)],Publications=as.integer(ap))
write_csv(AU,'results/tables/authors.csv')
jkey<-M$journal_key;lab<-M[!duplicated(jkey),c('journal_key','journal')];jlabel<-setNames(lab$journal,lab$journal_key)
jt<-sort(table(jkey),decreasing=TRUE)
JT<-data.frame(Journal=unname(jlabel[names(jt)]),Publications=as.integer(jt));JT<-JT[order(-JT$Publications,ascii(JT$Journal)),]
JT$Rank<-seq_len(nrow(JT));JT$Cumulative_publications<-cumsum(JT$Publications);JT$Percent<-100*JT$Publications/N
boundaries<-vapply(c(1,2),function(z)which(JT$Cumulative_publications>=z*N/3)[1],0L)
JT$Bradford_zone<-ifelse(JT$Rank<=boundaries[1],1,ifelse(JT$Rank<=boundaries[2],2,3))
BZ<-do.call(rbind,lapply(1:3,function(z)data.frame(Zone=z,Journals=sum(JT$Bradford_zone==z),Publications=sum(JT$Publications[JT$Bradford_zone==z]),Percent=100*sum(JT$Publications[JT$Bradford_zone==z])/N)))
write_csv(JT,'results/tables/journals.csv');write_csv(BZ,'results/tables/bradford_zones.csv')
prod<-as.integer(table(as.integer(ap)));ks<-as.integer(names(table(as.integer(ap))))
LK<-data.frame(Publications=ks,Authors=prod,Observed_fraction=prod/sum(prod))
lf<-lm(log10(Authors)~log10(Publications),data=LK);beta<--unname(coef(lf)[2]);r2<-summary(lf)$r.squared
LK$Fitted_regression_fraction<-10^predict(lf,newdata=LK)/sum(prod)
LK$Theoretical_beta2_fraction<-(LK$Publications^-2)/sum((1:max(ks))^-2)
write_csv(LK,'results/tables/lotka_distribution.csv')
write_csv(data.frame(beta=beta,R_squared=r2,unique_authors=sum(prod),one_paper_authors=sum(prod[ks==1]),one_paper_percent=100*sum(prod[ks==1])/sum(prod)),'results/tables/lotka_summary.csv')
pl<-read_csv('data/processed/publication_labels.csv');pl<-pl[match(M$candidate_id,pl$candidate_id),]
M$title<-pl$title;M$authors<-pl$authors;M$doi<-pl$doi
topcite<-function(db) {
 tc<-M[[paste0('TC_',db)]];ii<-which(!is.na(tc));oo<-ii[order(-tc[ii],M$title[ii])]
 z<-data.frame(Database=db,Candidate_ID=M$candidate_id[oo],Authors=M$authors[oo],Title=M$title[oo],Year=M$year[oo],DOI=M$doi[oo],TC=tc[oo],TC_per_year=tc[oo]/(2026-M$year[oo]+1))
 ym<-tapply(tc,M$year,mean,na.rm=TRUE);z$NTC<-ifelse(ym[as.character(z$Year)]>0,z$TC/ym[as.character(z$Year)],NA_real_);z
}
write_csv(topcite('WoS'),'results/tables/citations_wos.csv');write_csv(topcite('Scopus'),'results/tables/citations_scopus.csv')
kw<-lapply(M$author_keywords,split_items);kt<-sort(table(unlist(kw)),decreasing=TRUE)
KT<-data.frame(Keyword=names(kt),Documents=as.integer(kt),Percent_all_documents=100*as.integer(kt)/N)
write_csv(KT,'results/tables/author_keywords.csv')
YY<-data.frame(Year=min(M$year):max(M$year));YY$Documents<-as.integer(table(factor(M$year,levels=YY$Year)));YY$Cumulative<-cumsum(YY$Documents)
write_csv(YY,'results/tables/annual_production.csv')
stopifnot(sum(YY$Documents)==N,sum(JT$Publications)==N,sum(BZ$Publications)==N,
 all(CT$SCP+CT$MCP==CT$Publications),abs(sum(CT$Fractional_publications)-mapped)<1e-8,sum(LK$Authors)==nrow(AU))
metrics<-data.frame(metric=c('documents','year_min','year_max','mapped_country_documents','country_missing','countries','authors','single_paper_authors','single_paper_percent','lotka_beta','lotka_r2','sources','author_keyword_documents','selection_complete'),
 value=c(N,min(M$year),max(M$year),mapped,sum(nc==0),length(country_names),nrow(AU),sum(prod[ks==1]),100*sum(prod[ks==1])/sum(prod),beta,r2,nrow(JT),sum(lengths(kw)>0),1))
write_csv(metrics,'results/tables/summary_metrics.csv')
source('R/plot_core_indicators.R');plot_core_indicators('.',M,YY,JT,LK)
source('R/plot_temporal_trends.R');plot_temporal_trends('.')
source('R/plot_keyword_trends.R');plot_keyword_trends('.')
M$wos_ids<-ifelse(M$coverage %in% c('Both','WoS only'),'present','')
M$scopus_eids<-ifelse(M$coverage %in% c('Both','Scopus only'),'present','')
source('R/source_sensitivity.R');source_sensitivity('.',M,countries,countries_w,countries_s,jkey,jlabel)
source('R/forecast_publications.R');forecast_publications('.')
forecast_publications('.',start_year=2000,first_target=2012,output_tag='restricted_2000',figure_stem='FigureS3_forecasts_since_2000')
forecast_publications('.',first_target=2012,output_tag='matched_full',figure_stem='FigureS4_forecasts_matched_origins')
source('R/summarize_robustness.R');summarize_robustness('.')
capture.output(sessionInfo(),file='results/audit/public_reproduction_sessionInfo.txt')
cat('Reproduced all main bibliometrics and completed figures from derived inputs.\n')
