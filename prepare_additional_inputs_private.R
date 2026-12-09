# Optional: rebuild derived metadata using your locally held licensed exports.
# Run from the repository root:
# Rscript R/prepare_additional_inputs_private.R PRIVATE_PROJECT_DIRECTORY [OUTPUT_CSV]
options(stringsAsFactors=FALSE,encoding='UTF-8')
if(.Platform$OS.type=='windows')try(Sys.setlocale('LC_CTYPE','English_United States.utf8'),silent=TRUE)
source('R/read_source_exports.R')
args<-commandArgs(trailingOnly=TRUE)
if(!length(args))stop('Supply the private project directory containing data/raw/wos.bib and data/raw/scopus.csv.')
private_root<-normalizePath(args[1],winslash='/',mustWork=TRUE)
output<-if(length(args)>1)args[2]else 'data/processed/additional_record_metadata.csv'
W<-parse_wos(file.path(private_root,'data/raw/wos.bib'))
names(W)<-vapply(W,getv,'',k='Unique-ID')
S<-read_csv(file.path(private_root,'data/raw/scopus.csv'))
M<-read_csv('data/curation/record_source_ids.csv')
D<-read_csv('data/curation/institution_alias_patterns.csv')
stopifnot(!anyDuplicated(names(W)),!anyDuplicated(S$EID),nrow(M)==1321,!anyDuplicated(M$candidate_id))
fold<-function(s) {
  s<-chartr('ıİ','iI',s)
  s<-gsub('’',"'",s,fixed=TRUE);s<-gsub('\\&','&',s,fixed=TRUE)
  for(dash in c('–','—','‑','‐'))s<-gsub(dash,' ',s,fixed=TRUE)
  s<-iconv(s,from='UTF-8',to='ASCII//TRANSLIT',sub='')
  s[is.na(s)]<-'';tolower(gsub('[[:space:]]+',' ',s))
}
items<-function(s,sep=';')sort(unique(split_items(s,sep)),method='radix')
join<-function(z) {
  if(!length(z))return('')
  z<-as.character(z);z<-z[!is.na(z)&nzchar(z)]
  if(!length(z))return('')
  paste(sort(unique(z),method='radix'),collapse='; ')
}
out<-vector('list',nrow(M))
for(i in seq_len(nrow(M))) {
  wi<-items(M$wos_ids[i],' | ');si<-items(M$scopus_eids[i],' | ')
  stopifnot(all(wi %in% names(W)),all(si %in% S$EID))
  ws<-W[wi];ss<-S[match(si,S$EID),,drop=FALSE]
  wa<-vapply(ws,getv,'',k='Affiliation');sa<-ss$Affiliations
  txt<-fold(paste(c(wa,sa),collapse=' ; '))
  matched<-vapply(D$regex_normalized_affiliations,function(p)grepl(p,txt,perl=TRUE),FALSE)
  dw<-unlist(lapply(vapply(ws,getv,'',k='Type'),items),use.names=FALSE)
  sw<-vapply(ws,getv,'',k='Language');sl<-ss[['Language of Original Document']]
  nr<-vapply(ws,getv,'',k='Number-of-Cited-References')
  if(length(nr))stopifnot(all(grepl('^[0-9]+$',nr)))
  out[[i]]<-data.frame(candidate_id=M$candidate_id[i],languages_wos=join(sw),languages_scopus=join(sl),document_types_wos=join(dw),document_types_scopus=join(ss[['Document Type']]),cited_reference_count_wos=if(length(wi))sum(as.numeric(nr))else NA_real_,has_exported_affiliations=any(nzchar(c(wa,sa))),institutions=join(D$canonical_name[matched]))
}
out<-do.call(rbind,out)
dir.create(dirname(output),recursive=TRUE,showWarnings=FALSE)
write.csv(out,output,row.names=FALSE,na='',fileEncoding='UTF-8')
cat('Rebuilt',nrow(out),'derived metadata records from private exports:',output,'\n')
