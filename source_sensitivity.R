# Requires curated M, countries/countries_w/countries_s, jkey/jlabel from run_analysis.R.
source_sensitivity <- function(root,M,countries,countries_w,countries_s,jkey,jlabel) {
  out <- file.path(root,'results/source_comparison');dir.create(out,recursive=TRUE,showWarnings=FALSE)
  wr <- function(d,n) write.csv(d,file.path(out,n),row.names=FALSE,fileEncoding='UTF-8')
  ix <- list(WoS=which(nzchar(M$wos_ids)),Scopus=which(nzchar(M$scopus_eids)),Combined=seq_len(nrow(M)))
  wr(data.frame(candidate_id=M$candidate_id,year=M$year,wos_present=nzchar(M$wos_ids),
    scopus_present=nzchar(M$scopus_eids),countries_wos=vapply(countries_w,paste,'',collapse='; '),
    countries_scopus=vapply(countries_s,paste,'',collapse='; '),countries_combined=vapply(countries,paste,'',collapse='; '),
    journal_key=jkey,journal=unname(jlabel[jkey])),'publication_subset_inputs.csv')
  cc <- list(WoS=countries_w,Scopus=countries_s,Combined=countries)
  ys <- min(M$year):max(M$year)
  counts <- lapply(ix,function(i) as.integer(table(factor(M$year[i],levels=ys))))
  annual <- data.frame(Year=ys,WoS=counts$WoS,Scopus=counts$Scopus,Combined=counts$Combined)
  wr(annual,'annual_output_by_database.csv')
  summ <- do.call(rbind,lapply(names(ix),function(db) {
    i<-ix[[db]]; zz<-cc[[db]][i]; nc<-lengths(zz); a<-counts[[db]]
    data.frame(Dataset=db,Documents=length(i),Share_combined_percent=100*length(i)/nrow(M),
      First_year=min(M$year[i]),Last_year=max(M$year[i]),Countries=length(unique(unlist(zz))),
      Country_mapped_documents=sum(nc>0),Country_missing_documents=sum(nc==0),Journals=length(unique(jkey[i])),
      Peak_year=paste(ys[a==max(a)],collapse='; '),Peak_documents=max(a),Documents_2025=a[ys==2025],Documents_2026_partial=a[ys==2026])
  }))
  wr(summ,'dataset_summary.csv')
  make_ranks <- function(type) {
    labels<-if(type=='Country') sort(unique(unlist(countries))) else names(jlabel)
    zz<-lapply(names(ix),function(db) {
      i<-ix[[db]]
      n<-if(type=='Country') vapply(labels,function(c) sum(vapply(cc[[db]][i],function(z)c %in% z,FALSE)),0L) else
        as.integer(table(factor(jkey[i],levels=labels)))
      data.frame(Item=if(type=='Country') labels else unname(jlabel[labels]),Dataset=db,
        Publications=n,Percent=100*n/length(i),Rank=ifelse(n>0,rank(-n,ties.method='min'),NA_real_))
    })
    do.call(rbind,zz)
  }
  cr<-make_ranks('Country');jr<-make_ranks('Journal')
  wr(cr,'country_rankings.csv');wr(jr,'journal_rankings.csv')
  rank_summary <- function(d,a,b) {
    da<-d[d$Dataset==a,];db<-d[d$Dataset==b,];stopifnot(identical(da$Item,db$Item))
    top<-function(z) z$Item[order(-z$Publications,z$Item)][seq_len(min(10,sum(z$Publications>0)))]
    ta<-top(da);tb<-top(db)
    c(rho=cor(da$Publications,db$Publications,method='spearman'),top10_shared=length(intersect(ta,tb)),
      top10_jaccard=length(intersect(ta,tb))/length(union(ta,tb)))
  }
  pairs<-list(c('WoS','Scopus'),c('WoS','Combined'),c('Scopus','Combined'))
  agree<-do.call(rbind,lapply(pairs,function(p) {
    a<-p[1];b<-p[2];c1<-rank_summary(cr,a,b);j1<-rank_summary(jr,a,b)
    data.frame(Comparison=paste(a,b,sep=' vs '),Annual_Pearson=cor(counts[[a]][ys<=2025],counts[[b]][ys<=2025]),
      Annual_Spearman=cor(counts[[a]][ys<=2025],counts[[b]][ys<=2025],method='spearman'),
      Country_Spearman=c1[1],Country_top10_shared=c1[2],Country_top10_Jaccard=c1[3],
      Journal_Spearman=j1[1],Journal_top10_shared=j1[2],Journal_top10_Jaccard=j1[3])
  }))
  wr(agree,'agreement_statistics.csv')
  # One compact supplemental table: overview plus leading countries/journals.
  formatted<-function(d,type) {
    top<-unique(unlist(lapply(c('WoS','Scopus','Combined'),function(db) {
      x<-d[d$Dataset==db & d$Publications>0,];x$Item[order(-x$Publications,x$Item)][1:min(5,nrow(x))]
    })))
    do.call(rbind,lapply(top,function(item) {
      x<-d[d$Item==item,]
      val<-function(db) {z<-x[x$Dataset==db,];if(!z$Publications) return('0; unranked');
            sprintf('%d (%.1f%%); rank %d',z$Publications,z$Percent,z$Rank)}
      data.frame(Section=type,Indicator=item,WoS=val('WoS'),Scopus=val('Scopus'),Combined=val('Combined'))
    }))
  }
  overview<-do.call(rbind,lapply(c('Documents','Country_mapped_documents','Country_missing_documents','Countries','Journals','Documents_2025','Documents_2026_partial'),function(k) {
    v<-setNames(as.character(summ[[k]]),summ$Dataset)
    data.frame(Section='Overview',Indicator=k,WoS=v['WoS'],Scopus=v['Scopus'],Combined=v['Combined'])
  }))
  wr(rbind(overview,formatted(cr,'Country'),formatted(jr,'Journal')),'Supplementary_Table_S2_database_comparison.csv')
  stopifnot(sum(annual$Combined)==nrow(M),sum(annual$WoS)==length(ix$WoS),
    sum(annual$Scopus)==length(ix$Scopus),all(annual$WoS<=annual$Combined),all(annual$Scopus<=annual$Combined))
  writeLines(c('PASS: one record per deduplicated publication in each applicable subset.',
    'PASS: annual totals and subset containment.',
    'Country full-count percentages use all publications in the corresponding subset; missing affiliations are not zero countries.',
    'WoS and Scopus country ranks use their own exported affiliations; combined ranks use the union.',
    'Journal labels and publication years use the same curated metadata across subsets to isolate coverage effects.',
    'Spearman correlations use the union of all observed countries/journals with absent items assigned zero counts.',
    'Displayed ranks use minimum ranks for ties; top-ten overlap resolves boundary ties alphabetically (a descriptive convention).',
    'WoS and Scopus subsets include overlapping records; these are not disjoint WoS-only/Scopus-only groups.',
    'Retrieval date: 2 December 2026. General indicators include partial 2026; annual correlations use complete years through 2025. All unique records meeting bibliographic restrictions were retained; no additional content screening.'),file.path(out,'README_and_validation.txt'))
  print(summ);print(agree)
}
