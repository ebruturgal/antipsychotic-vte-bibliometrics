# Reproduce additional descriptive analyses from derived publication metadata.
# Raw abstracts, addresses and reference strings are not required.
additional_descriptive_analyses <- function(root='.') {
  options(stringsAsFactors=FALSE,scipen=12,encoding='UTF-8')
  if(.Platform$OS.type=='windows')try(Sys.setlocale('LC_CTYPE','English_United States.utf8'),silent=TRUE)
  read_csv<-function(p) {
    x<-rawToChar(readBin(p,'raw',n=file.info(p)$size));Encoding(x)<-'UTF-8'
    read.csv(text=sub('^\ufeff','',x),check.names=FALSE,colClasses='character',na.strings=NULL)
  }
  path<-function(p)file.path(root,p)
  write_csv<-function(d,p)write.csv(d,path(p),row.names=FALSE,na='',fileEncoding='UTF-8')
  split_items<-function(z) {
    if(is.na(z)||!nzchar(z))return(character())
    sort(unique(trimws(strsplit(z,';',fixed=TRUE)[[1]])),method='radix')
  }
  canon<-function(x)paste(sort(unique(x[nzchar(x)]),method='radix'),collapse=' | ')
  for(d in c('results/tables','results/audit'))dir.create(path(d),recursive=TRUE,showWarnings=FALSE)
  M<-read_csv(path('data/processed/publications.csv'))
  X<-read_csv(path('data/processed/additional_record_metadata.csv'))
  N<-nrow(M)
  stopifnot(N==1321,nrow(X)==N,!anyDuplicated(M$candidate_id),!anyDuplicated(X$candidate_id),setequal(M$candidate_id,X$candidate_id))
  X<-X[match(M$candidate_id,X$candidate_id),];rownames(X)<-NULL
  languages<-lapply(seq_len(N),function(i)unique(c(split_items(X$languages_wos[i]),split_items(X$languages_scopus[i]))))
  language_category<-vapply(languages,function(z)if(length(z))canon(z)else 'Missing','')
  distribution<-function(x,label) {
    z<-table(x);oo<-order(-as.integer(z),tolower(names(z)),method='radix')
    data.frame(Category=names(z)[oo],Publications=as.integer(z)[oo],Percent_all_documents=100*as.integer(z)[oo]/N,Denominator=N,check.names=FALSE)
  }
  LD<-distribution(language_category,'language')
  write_csv(LD,'results/tables/language_distribution.csv')
  types<-lapply(seq_len(N),function(i)unique(c(split_items(X$document_types_wos[i]),split_items(X$document_types_scopus[i]))))
  primary<-vapply(types,function(z) {
    p<-intersect(z,c('Article','Review'))
    if(setequal(p,c('Article','Review'))) 'Article/Review disagreement' else if(length(p)==1)p else 'Unclassified'
  },'')
  DT<-distribution(primary,'type');write_csv(DT,'results/tables/document_type_distribution.csv')
  extra<-unlist(lapply(types,setdiff,y=c('Article','Review')),use.names=FALSE)
  ET<-distribution(extra,'additional type');write_csv(ET,'results/tables/additional_document_type_labels.csv')
  write_csv(data.frame(candidate_id=M$candidate_id,Language_category=language_category,Document_type_category=primary), 'results/audit/language_document_type_membership.csv')
  disagreement<-which(primary=='Article/Review disagreement')
  stopifnot(all(nzchar(X$document_types_wos[disagreement])),all(nzchar(X$document_types_scopus[disagreement])))

  CI<-list();country_rows<-list()
  for(db in c('WoS','Scopus')) {
    covered<-M$coverage %in% c('Both',paste(db,'only'))
    tc<-suppressWarnings(as.numeric(M[[paste0('TC_',db)]]))
    stopifnot(all(!is.na(tc[covered])),all(is.na(tc[!covered])),all(tc[covered]>=0))
    vals<-sort(tc[covered],decreasing=TRUE);h<-max(c(0L,which(vals>=seq_along(vals))))
    stopifnot((h==0||vals[h]>=h),(h==length(vals)||vals[h+1]<h+1))
    nr<-suppressWarnings(as.numeric(X$cited_reference_count_wos))
    CI[[db]]<-data.frame(Database=db,Unique_indexed_publications=sum(covered),Publications_with_citation_counts=sum(!is.na(tc[covered])),Total_exported_citations=sum(vals),Mean_citations_per_publication=mean(vals),H_index=h,Total_exported_cited_reference_entries=if(db=='WoS')sum(nr[covered])else NA_real_)
    cl<-lapply(M[[if(db=='WoS')'countries_wos'else 'countries_scopus']],split_items)
    for(cc in sort(unique(unlist(cl)),method='radix')) {
      ii<-vapply(cl,function(z)cc %in% z,FALSE)&covered
      country_rows[[length(country_rows)+1L]]<-data.frame(Database=db,Country=cc,Documents=sum(ii),TC=sum(tc[ii]),AAC=mean(tc[ii]))
    }
    if(db=='WoS')stopifnot(sum(covered)==321,sum(!is.na(nr))==321,all(!is.na(nr[covered])))
  }
  CI<-do.call(rbind,CI);rownames(CI)<-NULL
  write_csv(CI,'results/tables/collection_citation_indicators.csv')
  write_csv(do.call(rbind,country_rows),'results/tables/country_citations_separate.csv')

  institutions<-lapply(X$institutions,split_items)
  registry<-read_csv(path('data/curation/institution_alias_patterns.csv'))
  stopifnot(all(unique(unlist(institutions)) %in% registry$canonical_name))
  freq<-table(unlist(institutions));oo<-order(-as.integer(freq),tolower(names(freq)),method='radix')
  IT<-data.frame(Institution=names(freq)[oo],Publications=as.integer(freq)[oo],Percent_all_documents=100*as.integer(freq)[oo]/N)
  IT$Rank<-rank(-IT$Publications,ties.method='min')
  write_csv(IT,'results/tables/leading_institutions.csv')
  edge<-do.call(rbind,lapply(seq_len(N),function(i)if(length(institutions[[i]]))data.frame(candidate_id=M$candidate_id[i],Institution=institutions[[i]])else NULL))
  stopifnot(!anyDuplicated(paste(edge$candidate_id,edge$Institution,sep='|')))
  write_csv(edge,'results/audit/institution_publication_membership.csv')
  has_aff<-tolower(X$has_exported_affiliations)=='true'
  write_csv(data.frame(Metric=c('Corpus publications','Publications with exported affiliation text','Publications matching at least one reviewed institution name','Publications without a reviewed institution match','Publications with affiliation text but no reviewed-name match','Publications without exported affiliation text','Reviewed institution name rules','Observed reviewed institution names'),Value=c(N,sum(has_aff),sum(lengths(institutions)>0),sum(lengths(institutions)==0),sum(has_aff&lengths(institutions)==0),sum(!has_aff),nrow(registry),nrow(IT))), 'results/audit/institution_registry_coverage.csv')

  K<-read_csv(path('results/tables/author_keyword_annual_trends.csv'))
  peaks<-lapply(unique(K$Keyword),function(kw) {
    r<-K[K$Keyword==kw,];count<-as.integer(r$Documents);yr<-as.integer(r$Year);positive<-count>0;pk<-max(count)
    data.frame(Keyword=kw,Total_documents=sum(count),First_nonzero_year=min(yr[positive]),Last_nonzero_year=max(yr[positive]),Peak_annual_documents=pk,Peak_years=paste(sort(yr[count==pk]),collapse='; '),Partial_2026_documents=sum(count[yr==2026]))
  })
  write_csv(do.call(rbind,peaks),'results/tables/author_keyword_peak_years.csv')
  stopifnot(sum(LD$Publications)==N,sum(DT$Publications)==N)
  checks<-data.frame(Check=c('Metadata IDs align with all 1321 publications','Language categories sum to corpus total','Primary type categories sum to corpus total','All article/review disagreements have both source labels','Source citation coverage has no missing values within source subsets','h-index boundary conditions','WoS reference counts cover all 321 WoS publications','Institution memberships are unique publication-name pairs','Institution labels belong to retained name registry','Keyword peak summaries generated from annual counts'),Passed=TRUE)
  write_csv(checks,'results/audit/additional_analysis_checks.csv')
  capture.output(sessionInfo(),file=path('results/audit/additional_analysis_sessionInfo.txt'))
  cat('Completed additional descriptive analyses for',N,'publications.\n')
  cat('Institution counts are limited to the reviewed name registry and are not a complete ranking of all reported institutions.\n')
  print(LD);print(DT);print(CI);print(head(IT,10))
  invisible(list(languages=LD,types=DT,citations=CI,institutions=IT))
}
